module Config.Constants
  ( myTerminal
  , myFont
  , myWorkspaces
  , excludedWS
  , wsTag
  , viewShift
  ) where

import Ukiran.HidingWindow (hiddenWorkspace)
import XMonad
import qualified XMonad.StackSet as W
import XMonad.Util.NamedScratchpad (scratchpadWorkspaceTag)

myTerminal :: String
myTerminal = "urxvtc"

myFont :: String
myFont = "xft:Iosevka:weight=bold:size=12.75:antialias=true"

myWorkspaces :: [String]
myWorkspaces = map show [1 .. 9 :: Int] ++ [hiddenWorkspace]

excludedWS :: [WorkspaceId]
excludedWS = [scratchpadWorkspaceTag, hiddenWorkspace]

wsTag :: Int -> WorkspaceId
wsTag n = myWorkspaces !! (n - 1)

viewShift :: WorkspaceId -> WindowSet -> WindowSet
viewShift i = W.greedyView i . W.shift i
