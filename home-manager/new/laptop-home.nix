{ pkgs, config, lib, ...}: 
let
  constants = import ./common-constants.nix; 

  # :NOTE: records battery state every 15s so a fast drain can be reconstructed
  # after the fact (this laptop went 100% -> 0% in ~30min on 2026-12-29 and the
  # journal holds no battery history to explain it). One TSV file per day in
  # ~/.local/state/battery-log/, pruned after BATTERY_LOG_RETAIN_DAYS (30).
  batteryLogger = pkgs.writeShellApplication {
    name = "battery-logger";
    runtimeInputs = [ pkgs.findutils pkgs.gawk pkgs.coreutils pkgs.procps ];
    text = ''
      battery="''${BATTERY_PATH:-/sys/class/power_supply/BAT0}"
      log_dir="''${BATTERY_LOG_DIR:-''${XDG_STATE_HOME:-$HOME/.local/state}/battery-log}"
      interval="''${BATTERY_LOG_INTERVAL:-15}"
      retain_days="''${BATTERY_LOG_RETAIN_DAYS:-30}"

      if [ ! -r "$battery/capacity" ]; then
        echo "battery-logger: no readable battery at $battery" >&2
        exit 1
      fi

      mkdir -p "$log_dir"

      # Print a sysfs attribute, or 0 when the driver does not expose it.
      sysfs() {
        if [ -r "$battery/$1" ]; then
          cat "$battery/$1"
        else
          printf '0'
        fi
      }

      last_day=""
      while :; do
        day="$(date +%F)"

        # Prune on startup and at each day rollover, so retention costs nothing
        # per sample. Each file is appended all day, so its mtime is that day's
        # last write.
        if [ "$day" != "$last_day" ]; then
          find "$log_dir" -maxdepth 1 -type f -name 'battery-*.tsv' \
            -mtime "+$retain_days" -delete
          last_day="$day"
        fi

        capacity="$(sysfs capacity)"
        status="$(sysfs status)"
        voltage="$(sysfs voltage_now)"
        current="$(sysfs current_now)"
        charge_full="$(sysfs charge_full)"

        ac=0
        if [ -r /sys/class/power_supply/AC/online ]; then
          ac="$(cat /sys/class/power_supply/AC/online)"
        fi

        # voltage_now is microvolts and current_now is microamps, so their
        # product needs 1e12 to land in watts.
        metrics="$(awk -v v="$voltage" -v i="$current" -v f="$charge_full" 'BEGIN {
          printf "%.2f\t%.3f\t%.2f\t%.0f", v / 1e6, i / 1e6, v * i / 1e12, f / 1000
        }')"

        load="$(awk '{ print $1 }' /proc/loadavg)"
        hot="$(ps -eo pcpu=,comm= --sort=-pcpu | head -n 1 \
          | awk '{ cpu = $1; $1 = ""; sub(/^ +/, ""); printf "%s:%s", $0, cpu }')"

        file="$log_dir/battery-$day.tsv"
        if [ ! -s "$file" ]; then
          printf 'timestamp\tcapacity_pct\tstatus\tvoltage_V\tcurrent_A\tpower_W\tcharge_full_mAh\tac_online\tload1\ttop_cpu\n' > "$file"
        fi
        printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
          "$(date -Is)" "$capacity" "$status" "$metrics" "$ac" "$load" "$hot" >> "$file"

        sleep "$interval"
      done
    '';
  };

  # :NOTE: nothing in an xmonad session consumes UPower's WarningLevel signal, so
  # low-battery warnings are otherwise invisible. Fires once per threshold per
  # discharge cycle (re-arming on charge) and warns early on a heavy draw, because
  # this laptop's worn pack can fall from 40% to dead in a few minutes.
  batteryNotify = pkgs.writeShellApplication {
    name = "battery-notify";
    runtimeInputs = [ pkgs.coreutils pkgs.gawk pkgs.libnotify ];
    text = ''
      battery="''${BATTERY_PATH:-/sys/class/power_supply/BAT0}"
      thresholds="''${BATTERY_NOTIFY_THRESHOLDS:-40 25 15 8}"
      critical_below="''${BATTERY_NOTIFY_CRITICAL_BELOW:-15}"
      heavy_watts="''${BATTERY_HEAVY_WATTS:-20}"
      poll="''${BATTERY_NOTIFY_INTERVAL:-15}"
      repeat_secs="''${BATTERY_NOTIFY_REPEAT:-60}"

      if [ ! -r "$battery/capacity" ]; then
        echo "battery-notify: no readable battery at $battery" >&2
        exit 1
      fi

      read -ra limits <<< "$thresholds"

      sysfs() {
        if [ -r "$battery/$1" ]; then
          cat "$battery/$1"
        else
          printf '0'
        fi
      }

      notify() {
        local urgency="$1" title="$2" body="$3" expiry=15000
        if [ "$urgency" = critical ]; then
          expiry=30000
        fi
        # A missing notification daemon must not kill the watcher.
        notify-send --app-name=Battery --urgency="$urgency" \
          --icon=battery-caution --expire-time="$expiry" "$title" "$body" || true
      }

      # Thresholds already announced in this discharge cycle.
      fired=" "
      heavy_done=0
      last_repeat=0

      while :; do
        capacity="$(sysfs capacity)"
        status="$(sysfs status)"

        case "$status" in
          Charging | Full)
            fired=" "
            heavy_done=0
            last_repeat=0
            ;;
          Discharging)
            voltage="$(sysfs voltage_now)"
            current="$(sysfs current_now)"
            charge_now="$(sysfs charge_now)"

            # Live watts and minutes-to-empty from the current discharge rate.
            read -r watts minutes <<< "$(awk \
              -v v="$voltage" -v i="$current" -v c="$charge_now" 'BEGIN {
                p = v * i / 1e12
                e = c * v / 1e12
                m = (p > 0) ? e / p * 60 : 0
                printf "%.1f %.0f", p, m
              }')"
            now="$(date +%s)"

            # At most one toast per sample: announce the highest threshold just
            # crossed, then retire everything below it, so a fast drop does not
            # stack three notifications at once.
            crossed=""
            for t in "''${limits[@]}"; do
              if [ "$capacity" -le "$t" ]; then
                case " $fired " in
                  *" $t "*) : ;;
                  *) if [ -z "$crossed" ]; then crossed="$t"; fi ;;
                esac
              fi
            done
            if [ -n "$crossed" ]; then
              for t in "''${limits[@]}"; do
                if [ "$capacity" -le "$t" ]; then
                  fired="$fired $t"
                fi
              done
              if [ "$crossed" -le "$critical_below" ]; then
                notify critical "Battery ''${capacity}%" \
                  "About ''${minutes} min left at ''${watts} W. Plug in now."
              else
                notify normal "Battery ''${capacity}%" \
                  "About ''${minutes} min left at ''${watts} W."
              fi
              last_repeat="$now"
            fi

            # A worn pack under a heavy load is how this laptop died in minutes.
            if [ "$heavy_done" -eq 0 ] \
              && awk -v w="$watts" -v h="$heavy_watts" 'BEGIN { exit !(w >= h) }'; then
              heavy_done=1
              last_repeat="$now"
              notify normal "Heavy draw on battery: ''${watts} W" \
                "About ''${minutes} min left. Close something or plug in."
            fi

            # Keep nagging at the lowest threshold; the gauge can collapse before
            # UPower's own critical action gets a chance to run.
            lowest="''${limits[-1]}"
            if [ "$capacity" -le "$lowest" ] \
              && [ "$((now - last_repeat))" -ge "$repeat_secs" ]; then
              last_repeat="$now"
              notify critical "Battery ''${capacity}%" \
                "About ''${minutes} min left. Plug in now."
            fi
            ;;
        esac

        sleep "$poll"
      done
    '';
  };

  # :NOTE: the ThinkPad Hybrid dock drives its video ports through DisplayLink
  # (evdi), which exposes them as DVI-I-<card>-<output>. Driving one of those at
  # 3840x2160 makes the pointer blink in and out on the laptop's own panel
  # (reproduced at 4K@60 and 4K@30; 1920x1080 is steady), so the dock screens
  # stay off until asked for, and come back capped:
  #   dock-display             # off; remembers which outputs were lit
  #   dock-display safe [MODE] # bring them back right of the panel (1080p)
  #   dock-display toggle
  #   dock-display list
  dockDisplay = pkgs.writeShellApplication {
    name = "dock-display";
    runtimeInputs = [ pkgs.xrandr pkgs.gawk ];
    text = ''
      state_dir="''${XDG_STATE_HOME:-$HOME/.local/state}/dock-display"
      state_file="$state_dir/outputs"

      # evdi names its connectors DVI-I-<card>-<output>. A lit output carries a
      # "<mode>+<x>+<y>" field; an unplugged dock still reports "connected"
      # (evdi cannot detect a monitor), so "connected" alone means nothing.
      active_outputs() {
        xrandr --query | awk '/^DVI-I-[0-9]+-[0-9]+ connected .*[0-9]+x[0-9]+\+/ { print $1 }'
      }

      connected_outputs() {
        xrandr --query | awk '/^DVI-I-[0-9]+-[0-9]+ connected / { print $1 }'
      }

      # The laptop panel, used as the anchor for positioning restored outputs.
      base_output() {
        xrandr --query | awk '
          / connected primary / { print $1; found = 1; exit }
          / connected / && !seen { seen = 1; fallback = $1 }
          END { if (!found && seen) print fallback }'
      }

      dock_off() {
        mapfile -t active < <(active_outputs)
        if [ "''${#active[@]}" -eq 0 ]; then
          return 0
        fi
        # Only remember outputs that were actually lit, so `safe` restores the
        # dock ports in use rather than every connector the dock reports.
        mkdir -p "$state_dir"
        printf '%s\n' "''${active[@]}" > "$state_file"
        for output in "''${active[@]}"; do
          xrandr --output "$output" --off
        done
      }

      dock_safe() {
        mode="''${1:-1920x1080}"
        mapfile -t connected < <(connected_outputs)
        saved=()
        if [ -s "$state_file" ]; then
          mapfile -t saved < "$state_file"
        fi

        targets=()
        if [ "''${#saved[@]}" -gt 0 ]; then
          for candidate in "''${saved[@]}"; do
            for attached in "''${connected[@]}"; do
              if [ "$candidate" = "$attached" ]; then
                targets+=("$candidate")
              fi
            done
          done
        else
          targets=("''${connected[@]}")
        fi

        if [ "''${#targets[@]}" -eq 0 ]; then
          echo "dock-display: no DisplayLink outputs attached" >&2
          return 1
        fi

        previous="$(base_output)"
        for output in "''${targets[@]}"; do
          xrandr --output "$output" --mode "$mode" --right-of "$previous"
          previous="$output"
        done
      }

      case "''${1:-off}" in
        list)
          mapfile -t active < <(active_outputs)
          mapfile -t connected < <(connected_outputs)
          echo "connected: ''${connected[*]:-none}"
          echo "active:    ''${active[*]:-none}"
          ;;
        off)
          dock_off
          ;;
        safe)
          dock_safe "''${2:-1920x1080}"
          ;;
        toggle)
          mapfile -t active < <(active_outputs)
          if [ "''${#active[@]}" -gt 0 ]; then
            dock_off
          else
            dock_safe "''${2:-1920x1080}"
          fi
          ;;
        *)
          echo "usage: dock-display [off | safe [MODE] | toggle | list]" >&2
          exit 2
          ;;
      esac
    '';
  };
in with constants;
{
  imports = [ ./common-home.nix ];

  home.packages = with pkgs; [
    sensible-utils # :NOTE: added
    xdg-utils # :NOTE: added
    libnotify # :NOTE: added
    wifitui # :NOTE: added
    zoom-us # :NOTE: added
    remmina # :NOTE: added
    xmessage # :NOTE: added
    x2goclient # :NOTE: added
    batteryLogger # :NOTE: battery drain logging
    batteryNotify # :NOTE: low-battery notifications
    dockDisplay # :NOTE: cap the dock's DisplayLink outputs (cursor blink)

    kdePackages.dolphin
  ];

  # :NOTE: user service, so samples follow the graphical login. Inspect the
  # newest file with: column -t -s $'\t' ~/.local/state/battery-log/battery-$(date +%F).tsv | tail -20
  systemd.user.services.battery-logger = {
    Unit = {
      Description = "Log battery state every 15s for drain diagnosis";
    };
    Service = {
      ExecStart = "${batteryLogger}/bin/battery-logger";
      Restart = "always";
      RestartSec = 10;
      Nice = 19;
    };
    Install.WantedBy = [ "default.target" ];
  };

  systemd.user.services.battery-notify = {
    Unit = {
      Description = "Low-battery notifications for a worn pack";
    };
    Service = {
      ExecStart = "${batteryNotify}/bin/battery-notify";
      Restart = "always";
      RestartSec = 10;
      Nice = 10;
    };
    Install.WantedBy = [ "default.target" ];
  };
  
  home.file.".background-image".source = my-laptop-background-image;
  
  home.sessionVariables = {
    MY_MACHINE_ID = "laptop";
  };

}
