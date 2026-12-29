import Control.Monad (when)
import Data.Char (toLower)
import Data.Default (def)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, isJust)
import Data.Monoid (All (..), appEndo)
import Graphics.X11.ExtraTypes.XF86
import Graphics.X11.Xlib.Extras (Event (..))
import MyTheme
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.IO
import Text.Read (readMaybe)
import XMonad
import XMonad.Actions.Search
import XMonad.Actions.Submap
import XMonad.Hooks.DynamicLog
import XMonad.Hooks.EwmhDesktops (addEwmhWorkspaceRename, disableEwmhManageDesktopViewport, ewmh, ewmhFullscreen)
import XMonad.Hooks.ManageDocks (avoidStruts, docks, manageDocks)
import XMonad.Hooks.ManageHelpers
import XMonad.Layout.Accordion
import XMonad.Layout.NoBorders
import XMonad.Layout.PerWorkspace
import XMonad.Layout.Tabbed
import XMonad.Prompt
import XMonad.Prompt.Shell
import XMonad.Prompt.Window
import qualified XMonad.StackSet as W
import XMonad.Util.EZConfig (additionalKeys)
import XMonad.Util.NamedScratchpad
import XMonad.Util.Run (spawnPipe)
import XMonad.Util.SpawnOnce (spawnOnce)

myModMask :: KeyMask
myModMask = mod4Mask -- Bind Mod to the windows key

myTheme :: MyTheme
myTheme = draculaTheme

fuzzyMatch :: String -> String -> Bool
fuzzyMatch [] _ = True
fuzzyMatch _ [] = False
fuzzyMatch xxs@(x : xs) (y : ys)
  | toLower x == toLower y = fuzzyMatch xs ys
  | otherwise = fuzzyMatch xxs ys

myXPConfig :: XPConfig
myXPConfig =
  def
    { fgColor = (_myTheme_xpConfigFgColor myTheme),
      searchPredicate = fuzzyMatch
    }

myLayoutHook = onWorkspace "9" ((smartBorders . avoidStruts) myLayout') $ ((smartBorders . avoidStruts) myLayout)
  where
    myLayout = tab ||| tiled ||| Accordion
    myLayout' = tiled ||| Accordion ||| tab
    tab = tabbed shrinkText (_myTheme_theme myTheme)
    tiled = Tall nmaster delta ratio
    nmaster = 1
    ratio = 1 / 2
    delta = 3 / 100

myManageHook hasNixGL =
  composeAll
    [ className =? "steam" <&&> title =? "Steam - Updating" --> doFloat,
      className =? "steam" <&&> title =? "Steam Login" --> doFloat,
      className =? "steam" <&&> title =? "Steam" --> doF (W.greedyView "3:game") <+> doShift "3:game",
      className =? "Spotify" --> doShift "4:mus",
      className =? "mpv" --> doShift "2:vid",
      className =? "vlc" --> doShift "2:vid",
      className =? "Chromium-browser" --> doShift "2:vid",
      className =? "FreeTube" --> doShift "2:vid",
      className =? "Emacs" --> doShift "9:dev",
      className =? "Termonad-linux-x86_64" --> doShift "8:term",
      className =? "Alacritty" --> doShift "8:term",
      className =? "kitty" --> doShift "8:term",
      resource =? "ee_term" --> doRectFloat (W.RationalRect 0.02 0.02 0.97 0.97),
      className =? "Xfce4-notifyd" --> doIgnore,
      isInProperty "_NET_WM_WINDOW_TYPE" "_NET_WM_WINDOW_TYPE_NOTIFICATION" --> doIgnore,
      title =? "Mozilla Firefox" --> doShift "1:web",
      (isFullscreen --> doFullFloat),
      manageDocks,
      namedScratchpadManageHook (myScratchPads hasNixGL),
      manageHook def
    ]

rectCentered :: Rational -> W.RationalRect
rectCentered percentage = W.RationalRect offset offset percentage percentage
  where
    offset = (1 - percentage) / 2

-- Scratchpads
myScratchPads :: Bool -> [NamedScratchpad]
myScratchPads hasNixGL = [btm, term, fileManager, lazygit, music, volumeControl]
  where
    btm = NS "btm" spawn' find manage'
      where
        spawn' = glWrapper hasNixGL "alacritty --class btm_term -e btm"
        find = className =? "btm_term"
        manage' = customFloating $ rectCentered 0.9
    volumeControl = NS "volumeControl" spawn' find manage'
      where
        spawn' = "pavucontrol"
        find = className =? "pavucontrol"
        manage' = customFloating $ rectCentered 0.9
    term = NS "term" spawn' find manage'
      where
        spawn' = glWrapper hasNixGL "alacritty --class scratchpad_term"
        find = className =? "scratchpad_term"
        manage' = customFloating $ rectCentered 0.9
    fileManager = NS "fileManager" spawn' find manage'
      where
        spawn' = "thunar"
        find = className =? "Thunar"
        manage' = customFloating $ rectCentered 0.9
    lazygit = NS "lazygit" spawn' find manage'
      where
        spawn' = glWrapper hasNixGL "alacritty --class lazygit_term -e lazygit"
        find = className =? "lazygit_term"
        manage' = customFloating $ rectCentered 0.95
    music = NS "music" spawn' find manage'
      where
        spawn' = glWrapper hasNixGL "alacritty --class spotify_term -e spotify_player"
        find = className =? "spotify_term"
        manage' = customFloating $ rectCentered 0.9

-- music = NS "music" spawn' find manage'
--   where
--     spawn' = "spotify"
--     find = className =? "Spotify"
--     manage' = customFloating $ rectCentered 0.9

openScratchPad :: Bool -> String -> X ()
openScratchPad hasNixGL = namedScratchpadAction (myScratchPads hasNixGL)

myPropertyChangeHook :: Bool -> Event -> X All
myPropertyChangeHook hasNixGL PropertyEvent {ev_window = w, ev_atom = atom} = do
  wmClassAtom <- getAtom "WM_CLASS"
  when (atom == wmClassAtom) $ do
    action <- runQuery (myManageHook hasNixGL) w
    windows (appEndo action)
  pure mempty
myPropertyChangeHook _ _ = pure mempty

audioPlayPauseCommand = "playerctl play-pause -p spotifyd,spotify,spotify_player,chromium,firefox"

audioPreviousCommand = "playerctl previous -p spotifyd,spotify,spotify_player,chromium,firefox"

audioNextCommand = "playerctl next -p spotifyd,spotify,spotify_player,chromium,firefox"

audioQueryTrackInfoCommand = "notify-send -i media-optical -t 1000 \"$(playerctl metadata artist) - $(playerctl metadata title)\""

audioLowerVolumeCommand = "amixer -D pulse sset Master 5%-; notify-send -i audio-volume-medium -t 1000 'Volume: '$(amixer -D pulse sget Master | grep 'Left:' | awk -F'[][]' '{ print $2 } ')"

audioRaiseVolumeCommand = "amixer -D pulse sset Master 5%+; notify-send -i audio-volume-medium -t 1000 'Volume: '$(amixer -D pulse sget Master | grep 'Left:' | awk -F'[][]' '{ print $2 } ')"

myStartupHook :: MyConfigMachine -> MyConfigBar -> X ()
myStartupHook myConfigMachine myConfigBar = do
  -- glx on both machines: picom's xrender backend rejects the dual_kawase blur
  -- from picom.conf ("Blur method 'dual_kawase' is not compatible with the
  -- 'xrender' backend"), so the laptop was silently running without blur.
  spawnOnce "picom --config ~/.config/picom/picom.conf --backend glx"
  -- The dock's DisplayLink outputs come up at 3840x2160, which makes the
  -- pointer blink in and out on the laptop panel (4K@60 and 4K@30 both blink,
  -- 1920x1080 is steady). Keep them off; `dock-display safe` (Mod+Shift+r)
  -- brings them back capped at 1080p.
  --
  -- evdi lights the outputs a second or two *after* xmonad starts, so a single
  -- `dock-display off` here is a no-op; the 4K output then pushes polybar's
  -- bottom strut below the panel and windows cover the bar. Poll every 2s for
  -- up to a minute, turning the outputs off as soon as they appear.
  when (myConfigMachine == Laptop) $
    spawnOnce "end=$(( $(date +%s) + 60 )); while [ $(date +%s) -lt $end ]; do if dock-display list | grep -qE '^active: +none$'; then sleep 2; else dock-display off; break; fi; done"
  spawnOnce "xfsettingsd"
  case myConfigBar of
    XMobar -> spawnOnce "stalonetray --geometry 1x1-0-0 --grow-gravity SE --icon-gravity SE --icon-size 16 --slot-size 24 --sticky --window-type dock --window-layer top --window-strut none --transparent --tint-color '#282A36'"
    Polybar -> spawnOnce "polybar main"
  spawn "xrdb ~/.Xresources"
  spawnOnce "systemctl --user start greenclip.service"
  when (myConfigMachine == Desktop) $ spawn "xmodmap -e 'keycode 118 = Pause'"
  spawn "xmodmap -e 'keycode 127 = Insert'"
  -- system tray apps
  spawnOnce "yad --notification --image='system-shutdown' --text='Power Menu' --command='rofi -show power-menu -modi power-menu:rofi-power-menu'"
  spawnOnce "yad --notification --image='applications-menu' --text='Applications' --command='jgmenu_run' --no-middle"
  spawnOnce "redshift-gtk"

main = do
  -- spawn "redshift -l 47.608013:-122.335167 -t 6500:3500" -- causes issues when starting it this way for some reason... :TODO: figure out why
  -- emacsDaemon <- spawnPipe "emacs --daemon" -- maybe re-enable this at some point... :TODO: figure out why svg-tag-mode causes issues when started as a daemon
  hasNixGL <- isJust <$> findExecutable "nixGL"
  myConfigMachine <- getConfigMachine
  myConfigBar <- getConfigBar
  xmproc <- case myConfigBar of
    XMobar -> Just <$> spawnPipe "xmobar"
    _ -> pure Nothing
  let baseConfig =
        def
          { manageHook = myManageHook hasNixGL,
            layoutHook = myLayoutHook,
            startupHook = myStartupHook myConfigMachine myConfigBar,
            logHook = case xmproc of
              Just handle ->
                dynamicLogWithPP
                  xmobarPP
                    { ppOutput = hPutStrLn handle,
                      ppTitle = xmobarColor (_myTheme_ppTitleColor myTheme) "" . shorten 50,
                      ppCurrent = xmobarColor (_myTheme_ppCurrentColor myTheme) "",
                      ppLayout = xmobarColor (_myTheme_ppLayoutColor myTheme) "",
                      ppSep = " | "
                    }
              Nothing -> pure (),
            handleEventHook = handleEventHook def <+> myPropertyChangeHook hasNixGL,
            modMask = myModMask,
            borderWidth = 2,
            normalBorderColor = (_myTheme_normalBorderColor myTheme),
            focusedBorderColor = (_myTheme_focusedBorderColor myTheme),
            workspaces = ["1:web", "2:vid", "3:game", "4:mus", "5", "6", "7", "8:term", "9:dev"]
          }
          `additionalKeys` [ ((myModMask .|. shiftMask, xK_z), spawn "xscreensaver-command -lock"),
                             ((myModMask, xK_p), spawn "rofi -show run"),
                             ((myModMask, xK_i), spawn "rofi -show window"),
                             ((myModMask, xK_o), spawn "play-yt-script"),
                             ((myModMask .|. shiftMask, xK_o), spawn "play-yt-script-format"),
                             ((myModMask, xK_s), promptSearch myXPConfig duckduckgo),
                             ((myModMask .|. shiftMask, xK_s), selectSearch duckduckgo),
                             ((myModMask, xK_v), spawn "rofi -show run"),
                             ((myModMask .|. shiftMask, xK_v), shellPrompt myXPConfig),
                             ((myModMask, xK_g), windowPrompt myXPConfig Goto allWindows),
                             ((myModMask .|. shiftMask, xK_g), windowPrompt myXPConfig Bring allWindows),
                             ((myModMask, xK_c), spawn "rofi -modi 'clipboard:greenclip print' -show clipboard -run-command '{cmd}'"),
                             ((myModMask, xK_y), spawn "ytfzf -D"),
                             ((myModMask .|. shiftMask, xK_y), spawn ("notify-send -t 3000 ' MyConfigMachine: " ++ (show myConfigMachine) ++ "'")),
                             ((myModMask, xK_r), spawn "xmodmap -e 'keycode 127 = Insert'"), -- Remaps 'Pause Break' key to Insert key
                             ((myModMask .|. shiftMask, xK_r), spawn $ case myConfigMachine of -- Set Monitors to Extend Mode (instead of mirror mode)
                                Desktop -> "xrandr --output DP-4 --auto --right-of DP-0"
                                Laptop -> "dock-display toggle"), -- dock screens on/off, capped (see dock-display)
                             ((myModMask, xK_backslash), openScratchPad hasNixGL "term"),
                             ((myModMask .|. shiftMask, xK_backslash), openScratchPad hasNixGL "lazygit"),
                             ((myModMask, xK_bracketright), openScratchPad hasNixGL "btm"),
                             ((myModMask .|. shiftMask, xK_bracketright), openScratchPad hasNixGL "volumeControl"),
                             ((myModMask, xK_bracketleft), openScratchPad hasNixGL "music"),
                             ((myModMask .|. shiftMask, xK_bracketleft), openScratchPad hasNixGL "fileManager"),
                             -- ((myModMask, xK_j), spawn "xdotool key Page_Down"), -- Remap mod+j, mod+k to page down / up
                             -- ((myModMask, xK_k), spawn "xdotool key Page_Up"),
                             ((myModMask, xK_d), spawnRofiBuku myConfigMachine),
                             ((myModMask, xK_F9), spawn audioQueryTrackInfoCommand),
                             ((0, xF86XK_AudioPlay), spawn audioPlayPauseCommand),
                             ((myModMask, xK_F12), spawn audioPlayPauseCommand),
                             ((0, xF86XK_AudioPrev), spawn audioPreviousCommand),
                             ((myModMask, xK_F10), spawn audioPreviousCommand),
                             ((0, xF86XK_AudioNext), spawn audioNextCommand),
                             ((myModMask, xK_F11), spawn audioNextCommand),
                             ((0, xF86XK_AudioLowerVolume), spawn audioLowerVolumeCommand),
                             ((myModMask, xK_Down), spawn audioLowerVolumeCommand),
                             ((0, xF86XK_AudioRaiseVolume), spawn audioRaiseVolumeCommand),
                             ((myModMask, xK_Up), spawn audioRaiseVolumeCommand),
                             ( (myModMask, xK_semicolon),
                               (submap . M.fromList) $
                                 [ ((0, xK_f), notifySpawn "sensible-browser"),
                                   ((0, xK_c), notifySpawn "chromium"),
                                   ((0, xK_v), notifySpawn "rofi-bluetooth"),
                                   ((0, xK_b), notifySpawn $ glWrapper hasNixGL "alacritty -e bluetoothctl"),
                                   ((0, xK_s), notifySpawn "spotify"),
                                   ((shiftMask, xK_s), spawn "rofi -show ssh -ssh-command 'kitty --class ssh_term {ssh-client} {host}'"),
                                   ((0, xK_a), notifySpawn "steam"),
                                   ((0, xK_p), notifySpawn "pavucontrol"),
                                   ((0, xK_m), notifySpawn "gnome-system-monitor"),
                                   ((0, xK_r), notifySpawn $ glWrapper hasNixGL "alacritty --class ranger_term -e ranger"),
                                   ((0, xK_y), notifySpawn $ glWrapper hasNixGL "alacritty --class yazi_term -e yazi"),
                                   ((0, xK_t), notifySpawn "thunar"),
                                   ((0, xK_d), notifySpawn $ glWrapper hasNixGL "alacritty -e dropbox"),
                                   ((0, xK_x), notifySpawn $ glWrapper hasNixGL "alacritty"),
                                   ((0, xK_k), notifySpawn $ glWrapper hasNixGL "kitty"),
                                   ((0, xK_e), notifySpawn "emacsclient -n -c"),
                                   ((shiftMask, xK_e), notifySpawn "emacs"),
                                   ((0, xK_i), spawn "rofi -modi emoji -show emoji -font 'Noto Color Emoji 12'"),
                                   ((0, xK_g), spawn "rofi -modi games -show games -theme games-default")
                                 ]
                             )
                           ]
  xmonad $
    docks $
      ewmhFullscreen $
        disableEwmhManageDesktopViewport $
          addEwmhWorkspaceRename (pure (\_ workspace -> W.tag workspace)) $
            ewmh baseConfig

notifySpawn s = do
  spawn ("notify-send -t 3000 'Launching " ++ s ++ "'")
  spawn s

glWrapper hasNixGL s =
  if hasNixGL
    then "nixGL " ++ s
    else s

spawnRofiBuku myConfigMachine = do
  let cmd = case myConfigMachine of
        Desktop -> "rofi-buku"
        Laptop -> "rofi-buku"
  spawn cmd

data MyConfigMachine = Desktop | Laptop
  deriving (Show, Read, Eq, Enum, Bounded)

readConfigMachineFromStr s =
  case (map toLower s) of
    "desktop" -> Just Desktop
    "laptop" -> Just Laptop
    _ -> Nothing

getConfigMachine :: IO MyConfigMachine
getConfigMachine = do
  mbString <- lookupEnv "MY_MACHINE_ID"
  let config :: Maybe MyConfigMachine
      -- config = mbString >>= readMaybe
      config = mbString >>= readConfigMachineFromStr
  return $ fromMaybe Desktop config

getConfigBar :: IO MyConfigBar
getConfigBar = do
  mbString <- lookupEnv "MY_CONFIG_BAR"
  pure $ case fmap (map toLower) mbString of
    Just "xmobar" -> XMobar
    _ -> Polybar

data MyConfigBar = XMobar | Polybar
  deriving (Show, Read, Eq, Enum, Bounded)
