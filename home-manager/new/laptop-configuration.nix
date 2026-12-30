{ config, lib, pkgs, ... }:

let
  constants = import ./common-constants.nix; 
in
{
  imports =
    [ # Include the results of the hardware scan.
      ./laptop-hardware-configuration.nix
      ./common-configuration.nix
    ];

  networking.hostName = "${constants.my-laptop-hostname}"; # Define your hostname.

  # The ThinkPad Hybrid USB-C dock uses DisplayLink for its monitor outputs.
  # Keep modesetting for the laptop's Intel GPU and add the DisplayLink driver
  # for the dock's USB graphics adapter.
  services.xserver.videoDrivers = [ "modesetting" "displaylink" ];

  # The dock's DisplayLink driver makes poweroff/reboot slow, and it looks like
  # a hang on the login screen. What happens on shutdown:
  #
  #   1. the session ends and lightdm respawns the greeter, whose X server
  #      grabs the evdi virtual outputs of the dock,
  #   2. dlm.service (DisplayLinkManager) is ordered After=display-manager.service
  #      so on shutdown it has to stop *before* the display manager, but it
  #      keeps waiting for its evdi clients (that new greeter X) to go away,
  #   3. neither side can proceed until DisplayLinkManager's own ~30s timeout
  #      expires, so you sit on a dead login screen for half a minute.
  #
  # Killing dlm hard on stop breaks that circular wait. It is a userspace
  # display helper and the evdi kernel side is torn down with the rest of the
  # system anyway, so there is nothing to wait for.
  systemd.services.dlm.serviceConfig = {
    KillSignal = "SIGKILL";
    TimeoutStopSec = "3s";
  };

  # Second half of the same problem. nixpkgs' displaylink module sets
  # powerManagement.powerDownCommands, which ends up in post-boot.service's
  # ExecStop, i.e. it runs *at shutdown*:
  #
  #   while read -n 1 -t 1 < /tmp/PmMessagesPort_out; do : ; done;
  #   echo "S" > /tmp/PmMessagesPort_in
  #
  # /tmp/PmMessagesPort_in is a FIFO whose only reader is DisplayLinkManager,
  # and dlm.service has already been stopped by the time this runs, so opening
  # it for writing blocks forever and systemd burns its full 90s stop timeout
  # ("post-boot.service: Stopping timed out. Terminating."). The handshake can
  # never succeed at shutdown, so drop it there; the copy in
  # sleep-actions.service (the actual suspend/resume handshake) is untouched.
  systemd.services.post-boot.preStop = lib.mkForce "";

  # If a shutdown ever wedges for real, the hardware watchdog cuts the power.
  # Its default is 10 minutes; two is plenty here (normal shutdown is seconds)
  # and means a stuck shutdown recovers instead of looking hung.
  systemd.settings.Manager.ShutdownWatchdogSec = "2min";

  # Configure the laptop touchpad through libinput.
  services.xserver.libinput = {
    enable = true;

    touchpad = {
      tapping = true;
      naturalScrolling = true;
      disableWhileTyping = true;
      scrollMethod = "twofinger";
      clickMethod = "clickfinger";
    };
  };

  # Battery/power diagnostics. powertop needs root for its measurements and
  # tuning suggestions, so keep it in the system profile: `sudo powertop`.
  # The msr module gives powertop /dev/cpu/*/msr, which its Idle stats and
  # Frequency stats tabs read; without it those tabs are mostly empty.
  environment.systemPackages = with pkgs; [
    powertop
  ];
  boot.kernelModules = [ "msr" ];

  # This pack holds ~20% of its design capacity, so UPower's stock 20/5/2%
  # thresholds leave no runway: 2% is roughly 40 seconds here. Give the
  # CriticalPowerAction (HybridSleep) time to actually finish.
  services.upower = {
    percentageLow = 30;
    percentageCritical = 15;
    percentageAction = 8;
  };

  # Configure network proxy if necessary
  # networking.proxy.default = "http://user:password@proxy:port/";
  # networking.proxy.noProxy = "127.0.0.1,localhost,internal.domain";

  services.openssh = {
    enable = true;
    settings = {
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      PubkeyAuthentication = true;
      AuthenticationMethods = "publickey";
    };
  };

  users.users.dono.openssh.authorizedKeys.keys = [
    "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABgQDSAhZLuuy3jGHr6a+lN4+a8okitxOlUqaVMOgWOf0TJ2uQiBw8bmmXhLNLESVG1uDwKXr81+8nXqrU8GYSl+MRgqN8826Ev9a7Eq5khjsaDb5OmHP9M+TZ9CLVqsmbTGEkXHWLqYjobL/EXrMaVdY7lwAb15DuyqM3mE2WSkocWadKkiQ9zunnlirl9dMursqJuiiyIJ2/hgUiU2P6ioygNXmVkT4Py4Ti5UG0UY9KO7+9vAR093WQUseX9/BSkN66k498JaipwdaQfPRk8VfBuVaxUaGGn7o3KWm5MqSqdGbBH2FXKR03EiV/fjkUJgDCziNTzIYuCi2wc7PsQy6lLonAhiCLpTSKqlXvQRBjxYt7fO9wd3geXLQlvuRVruokkW/PTGH8JVZZQxCupc8CGb4Qkr/NEXzHZM0wxfuh1w8wfWPeHPdb43KdKWs1HjB/5cWhxCSMf2+XnVF8OWqtv/iF0as6r+8Yj0AeHiWo4UuH19vQpwxFQ2ORLuFaXj0= dono@van"
  ];
}
