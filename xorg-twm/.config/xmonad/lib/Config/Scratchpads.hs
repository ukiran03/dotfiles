module Config.Scratchpads
  ( myScratchpads
  ) where

import Config.Constants (myTerminal)
import XMonad
import qualified XMonad.StackSet as W
import XMonad.Util.NamedScratchpad
  ( NamedScratchpad(NS)
  , customFloating
  )

import XMonad.Hooks.ManageHelpers
  ( doCenterFloat
  , doFullFloat
  , doLower
  , doRectFloat
  , isDialog
  , isFullscreen
  )

myScratchpads :: [NamedScratchpad]
myScratchpads =
  [ NS
      "ncmpcpp"
      (myTerminal ++ " -name ncmpcpp -e ncmpcpp")
      (title =? "ncmpcpp")
      (customFloating $ W.RationalRect (1 / 6) (1 / 6) (2 / 3) (2 / 3))
  , NS
      "Main"
      (myTerminal ++ " -name Main -e tmux new-session -A -s 'Main'")
      (title =? "Main" <&&> appName =? "Main" <&&> resource =? "Main")
      (doRectFloat $ W.RationalRect (1 / 20) (1 / 20) (18 / 20) (18 / 20))
  ]
