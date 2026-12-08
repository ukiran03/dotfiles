-- -*- compile-command: "xmonad --recompile" -*-
import Colors.Current
import Config.Bar (makeXmobarPP)
import Config.Constants (myTerminal, myWorkspaces)
import Config.Hooks (myHandleEventHook, myLogHook, myStartupHook)
import Config.Keys (myKeys)
import Config.Layouts (myLayouts)
import Config.Manage (myManageHook)
import XMonad
import XMonad.Actions.Prefix (usePrefixArgument)
import XMonad.Actions.ToggleFullFloat (toggleFullFloatEwmhFullscreen)
import XMonad.Hooks.EwmhDesktops (ewmh, ewmhFullscreen)
import XMonad.Hooks.ManageDocks (docks)
import XMonad.Hooks.StatusBar (defToggleStrutsKey, statusBarProp, withEasySB)
import XMonad.Util.EZConfig (additionalKeysP, removeKeysP)

main :: IO ()
main =
  xmonad
    . toggleFullFloatEwmhFullscreen
    . usePrefixArgument "M-u"
    . ewmhFullscreen
    . ewmh
    . withEasySB
        (statusBarProp
           ("/home/ukiran/.config/xmobar/xmobar-uk " ++ colorScheme)
           makeXmobarPP)
        defToggleStrutsKey
    . docks
    $ myConfig `additionalKeysP` myKeys

myConfig =
  def
    { modMask = mod4Mask
    , layoutHook = myLayouts
    , manageHook = myManageHook
    , handleEventHook = myHandleEventHook
    , startupHook = myStartupHook
    , workspaces = myWorkspaces
    , terminal = myTerminal
    , logHook = myLogHook
    , borderWidth = 5
    , normalBorderColor = colorInactive
    , focusedBorderColor = colorActive
    }
