module Config.Keys
  ( myKeys
  ) where

import Config.Constants (excludedWS, myTerminal, myWorkspaces, viewShift)
import Config.Layouts
import Config.Prompts
  ( confirmPromptCfg
  , myTermXPConfig
  , normalPromptCfg
  , termCmdPrompt
  )
import Config.Scratchpads (myScratchpads)
import Control.Monad (unless)
import qualified Data.Map as M
import System.Exit (ExitCode(ExitSuccess), exitWith)
import Ukiran.HidingWindow
  ( hideFocusedWindow
  , isWindowHidden
  -- , unhideAllCurrentWorkspace
  , unhideLastWindow
  -- , unhidePromptCurrent
  )
import XMonad
import qualified XMonad.StackSet as W

import XMonad.Actions.CopyWindow (copy, copyToAll, kill1, killAllOtherCopies)
import XMonad.Actions.CycleWS
  ( Direction1D(..)
  , WSType(..)
  , emptyWS
  , hiddenWS
  , ignoringWSs
  , moveTo
  , shiftTo
  , toggleOrDoSkip
  , toggleWS'
  )
import XMonad.Actions.EasyMotion (EasyMotionConfig(..), selectWindow, textSize)
import XMonad.Actions.Prefix (PrefixArgument(Raw), withPrefixArgument)
import XMonad.Actions.Promote
import XMonad.Actions.RotSlaves (rotSlavesDown, rotSlavesUp)
import XMonad.Actions.SwapWorkspaces (swapWithCurrent)
import XMonad.Actions.ToggleFullFloat (toggleFullFloat)
import XMonad.Actions.WithAll (killAll, killOthers)

import XMonad.Hooks.RefocusLast (toggleFocus)

import XMonad.Layout.Maximize (maximizeRestore)
import XMonad.Layout.ResizableTile (MirrorResize(..), ResizableTall(..))
import XMonad.Layout.Spacing
  ( decWindowSpacing
  , incWindowSpacing
  , toggleWindowSpacingEnabled
  )

import XMonad.Prompt.ConfirmPrompt (confirmPrompt)
import XMonad.Prompt.Man (manPrompt)
import XMonad.Prompt.Window (WindowPrompt(BringCopy), allWindows, windowPrompt)

import XMonad.Util.NamedScratchpad (namedScratchpadAction)

toggleShiftDynamic :: [WorkspaceId] -> X ()
toggleShiftDynamic skips = do
  ws <- gets (W.workspaces . windowset)
  cur <- gets (W.currentTag . windowset)
  case [W.tag w | w <- ws, W.tag w `notElem` skips, W.tag w /= cur] of
    [] -> pure ()
    (x:_) -> toggleOrDoSkip skips viewShift x

myFocusMaster :: X ()
myFocusMaster =
  withWindowSet $ \wset ->
    case W.index wset of
      (x:_)
        | Just x == W.peek wset -> toggleFocus
      _ -> windows W.focusMaster

kill' :: X ()
kill' =
  withFocused $ \w -> do
    hidden <- isWindowHidden w
    unless hidden kill1

-- { Keybindings }
myKeys :: [(String, X ())]
myKeys =
  [ ( "M-C-S-<Escape>"
    , confirmPrompt confirmPromptCfg "exit Xmonad" $ io (exitWith ExitSuccess))
  , ("M-p m", manPrompt normalPromptCfg)
  , ("M-p s", termCmdPrompt myTermXPConfig)
  , ("M-p p", spawn "rofi-pass")
  , ("M-a", spawn "rofi -show drun -show-icons")
  , ( "M-w"
    , withPrefixArgument $ \prefix ->
        case prefix of
          Raw _ -> spawn "rofi -show windowcd"
          _ -> spawn "rofi -show window -show-icons")
  , ("M-s", spawn "rofi -show run")
  , ("M-d", spawn "rofi -show filebrowser -show-icons")
  , ("M-e e", spawn "emacsclient -c -a 'emacs'")
  , ("M-e m", spawn "emacsclient -c -a 'emacs' --eval '(progn (notmuch))'")
  , ("M-e f", spawn "emacsclient -c -a 'emacs' --eval '(progn (elfeed))'")
  , ("M-<Return>", spawn (myTerminal ++ " -e tmux new-session -A -s 'Main'"))
  , ("M-<End>", namedScratchpadAction myScratchpads "Main")
  , ("M-<F1>", namedScratchpadAction myScratchpads "ncmpcpp")
  , ("M-<Insert>", namedScratchpadAction myScratchpads "qalc")
  , ("M-g", rotSlavesDown)
  , ("M-S-g", rotSlavesUp)
  , ("M-S-.", shiftTo Next nonWS >> moveTo Next nonWS)
  , ("M-S-,", shiftTo Prev nonWS >> moveTo Prev nonWS)
  , ("M-M1-.", shiftTo Next nonWS)
  , ("M-M1-,", shiftTo Prev nonWS)
  , ("M-S-'", shiftTo Next (hiddenWS :&: Not emptyWS :&: ignoredWS))
  , ("M-S-;", shiftTo Prev (hiddenWS :&: Not emptyWS :&: ignoredWS))
  , ("M-.", moveTo Next nonWS)
  , ("M-,", moveTo Prev nonWS)
  , ("M-C-'", moveTo Next (hiddenWS :&: emptyWS :&: ignoredWS))
  , ("M-C-;", moveTo Prev (hiddenWS :&: emptyWS :&: ignoredWS))
  , ("M-'", moveTo Next (hiddenWS :&: Not emptyWS :&: ignoredWS))
  , ("M-;", moveTo Prev (hiddenWS :&: Not emptyWS :&: ignoredWS))
  , ("M-<Backspace>", toggleWS' excludedWS)
  , ("M-S-<Backspace>", toggleShiftDynamic excludedWS)
  , ("M-l", sendMessage Expand)
  , ("M-h", sendMessage Shrink)
  , ("M-S-l", sendMessage MirrorShrink)
  , ("M-S-h", sendMessage MirrorExpand)
  , ("M-t", withFocused toggleFloat)
  , ("M-S-f", withFocused toggleFullFloat)
  , ("M-<Space>", nextCustomLayout)
  , ("M-M1-<Space>", prevCustomLayout)
  ]
    ++ [ ("M-q", kill')
       , ("M-C-q", kill)
       , ( "M-S-q"
         , withPrefixArgument $ \prefix ->
             case prefix of
               Raw _ ->
                 confirmPrompt confirmPromptCfg "kill ALL WINDOWS" $ killAll
               _ ->
                 confirmPrompt confirmPromptCfg "kill ALL OTHER WINDOWS"
                   $ killOthers)
       , ("M-i", hideFocusedWindow)
       , ("M-S-i", unhideLastWindow)
       , ("M-f", withFocused (sendMessage . maximizeRestore))
       , ("M-<Tab>", windows W.focusDown)
       , ("M-S-<Tab>", windows W.focusUp)
       , ("M-j", windows W.focusDown)
       , ("M-k", windows W.focusUp)
       , ("M-m", myFocusMaster)
       , ("M-S-m", promote) -- promote to master
       , ("M-C-m", windows W.shiftMaster)
       , ("M-S-j", windows W.swapDown)
       , ("M-S-k", windows W.swapUp)
       ]
    ++ [ ("M-" ++ m ++ k, windows $ f i)
       | (i, k) <- zip myWorkspaces (map show [1 :: Int ..])
       , (f, m) <-
           [ (W.view, "")
           , (W.shift, "S-")
           , (viewShift, "C-")
           , (copy, "c ")
           , (swapWithCurrent, "M1-")
           ]
       ]
    ++ [ ("M-c w", windowPrompt normalPromptCfg BringCopy allWindows)
       , ("M-c a", windows copyToAll)
       , ( "M-c x"
         , confirmPrompt confirmPromptCfg "kill other copies"
             $ killAllOtherCopies)
       , ("M-c q", kill1)
       , ("M-S-[", decWindowSpacing 2)
       , ("M-S-]", incWindowSpacing 2)
       , ("M-C-<Space>", toggleWindowSpacingEnabled)
       ]
  where
    ignoredWS = ignoringWSs excludedWS
    nonWS = WSIs (pure (\ws -> W.tag ws `notElem` excludedWS))
    toggleFloat w =
      windows
        (\s ->
           if M.member w (W.floating s)
             then W.sink w s
             else W.float w (W.RationalRect (1 / 8) (1 / 8) (3 / 4) (3 / 4)) s)
