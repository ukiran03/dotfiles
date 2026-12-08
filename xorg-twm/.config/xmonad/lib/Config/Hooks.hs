module Config.Hooks
  ( myLogHook
  , myStartupHook
  , myHandleEventHook
  ) where

import Colors.Current
import Data.Monoid (All)
import Ukiran.HidingWindow (syncHiddenTags)
import XMonad
import XMonad.Actions.UpdatePointer (updatePointer)
import XMonad.Hooks.RefocusLast (refocusLastLogHook)
import XMonad.Hooks.ShowWName (SWNConfig(..), showWNameLogHook)
import XMonad.Util.Hacks
  ( trayerPaddingXmobarEventHook
  , windowedFullscreenFixEventHook
  )
import XMonad.Util.SpawnOnce (spawnOnce)

mySWNConfig :: SWNConfig
mySWNConfig =
  def
    { swn_font = "xft:Iosevka:weight=bold:size=31.25:antialias=true"
    , swn_bgcolor = colorActive
    , swn_color = colorWhite
    , swn_fade = 1
    }

myLogHook :: X ()
myLogHook = do
  showWNameLogHook mySWNConfig
  refocusLastLogHook
  updatePointer (0.5, 0.7) (0, 0)

myHandleEventHook :: Event -> X All
myHandleEventHook =
  windowedFullscreenFixEventHook <> trayerPaddingXmobarEventHook

myStartupHook :: X ()
myStartupHook = do
  syncHiddenTags
  spawnOnce "bash $HOME/.config/startup/xtwm_startup.sh"
  spawnOnce
    ("trayer --edge top --align right --widthtype request --SetDockType true "
       ++ "--SetPartialStrut true --expand true --transparent true "
       ++ "--alpha 0 --tint "
       ++ colorTrayer
       ++ " --height 21 &")
