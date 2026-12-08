module Config.Manage
  ( myManageHook
  ) where

import Config.Constants (wsTag)
import Config.Scratchpads (myScratchpads)
import Control.Monad (liftM2)
import Data.Ratio ((%))
import XMonad
import XMonad.Hooks.ManageDocks (checkDock)
import XMonad.Hooks.ManageHelpers
  ( doCenterFloat
  , doFullFloat
  , doLower
  , doRectFloat
  , isDialog
  , isFullscreen
  )
import qualified XMonad.StackSet as W
import XMonad.Util.NamedScratchpad (namedScratchpadManageHook)

myManageHook :: ManageHook
myManageHook =
  composeAll
    [ className =? "Gimp" --> viewShiftHook (wsTag 8)
    , title =? "World" --> halfRect
    , title =? "tinee" --> halfRect
    , title =? "EEverywhere" --> viewShiftHook (wsTag 9)
    , className =? "mpv" --> halfRect
    , className =? "Firefox" <&&> resource =? "Toolkit" --> doFloat
    , resource =? "desktop_window" --> doIgnore
    , className =? "gumdialog" --> doCenterFloat
    , title =? "Gum Dialog" --> doCenterFloat
    , className =? "Brave-browser" --> viewShiftHook (wsTag 1)
    , className =? "Helium" --> viewShiftHook (wsTag 1)
    , className =? "Vivaldi-stable" --> viewShiftHook (wsTag 1)
    , className =? "TelegramDesktop" --> viewShiftHook (wsTag 9)
    , className =? "Tor Browser" --> viewShiftHook (wsTag 9)
    , className =? "calibre" --> viewShiftHook (wsTag 9)
    , className =? "qBittorrent" --> viewShiftHook (wsTag 9)
    , className =? "Liferea" --> viewShiftHook (wsTag 8)
    , className =? "Wireshark" --> viewShiftHook (wsTag 8)
    , className =? "Thunderbird" --> viewShiftHook (wsTag 8)
    , className =? "Blender" --> viewShiftHook (wsTag 8)
    , className =? "Inkscape" --> viewShiftHook (wsTag 8)
    , className
        =? "qBittorrent"
        <&&> title
        =? "Open Torrent Files"
        --> doRectFloat (W.RationalRect (1 / 6) (1 / 6) (2 / 3) (2 / 3))
    , isDialog --> doCenterFloat
    , isFullscreen --> doFullFloat
    , checkDock --> doLower
    ]
    <> namedScratchpadManageHook myScratchpads
  where
    halfRect = doRectFloat (W.RationalRect (1 % 4) (1 % 4) (1 % 2) (1 % 2))
    viewShiftHook = doF . liftM2 (.) W.greedyView W.shift
