-- -*- compile-command: "xmonad --recompile" -*-
import Colors.Current
import Control.Monad (liftM2, unless)
import qualified Data.Map as M
import Data.Ratio ((%))
import System.Exit
import Ukiran.HidingWindow
import XMonad
import qualified XMonad.StackSet as W

import XMonad.Actions.CopyWindow
  ( copiesPP
  , copy
  , copyToAll
  , kill1
  , killAllOtherCopies
  )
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
import XMonad.Actions.Prefix
  ( PrefixArgument(Raw)
  , usePrefixArgument
  , withPrefixArgument
  )
import XMonad.Actions.Promote
import XMonad.Actions.RotSlaves (rotSlavesDown, rotSlavesUp)
import XMonad.Actions.SwapWorkspaces (swapWithCurrent)
import XMonad.Actions.ToggleFullFloat
  ( toggleFullFloat
  , toggleFullFloatEwmhFullscreen
  )
import XMonad.Actions.UpdatePointer (updatePointer)
import XMonad.Actions.WithAll (killAll, killOthers)

import XMonad.Hooks.EwmhDesktops (ewmh, ewmhFullscreen)
import XMonad.Hooks.ManageDocks (avoidStruts, checkDock, docks)
import XMonad.Hooks.ManageHelpers
  ( doCenterFloat
  , doFullFloat
  , doLower
  , doRectFloat
  , isDialog
  , isFullscreen
  )
import XMonad.Hooks.RefocusLast (refocusLastLogHook, toggleFocus)
import XMonad.Hooks.ShowWName (SWNConfig(..), showWNameLogHook)
import XMonad.Hooks.StatusBar (defToggleStrutsKey, statusBarProp, withEasySB)
import XMonad.Hooks.StatusBar.PP
  ( PP(..)
  , filterOutWsPP
  , ppSep
  , shorten
  , wrap
  , xmobarColor
  , xmobarRaw
  , xmobarStrip
  )

import XMonad.Layout.LayoutModifier (ModifiedLayout)
import XMonad.Layout.Magnifier (MagnifyThis(NoMaster), magnify)
import XMonad.Layout.Maximize (maximizeRestore, maximizeWithPadding)
import XMonad.Layout.NoBorders (smartBorders)
import XMonad.Layout.PerWorkspace (onWorkspaces)
import XMonad.Layout.Renamed (Rename(Replace), renamed)
import XMonad.Layout.ResizableTile (MirrorResize(..), ResizableTall(..))
import XMonad.Layout.Spacing
  ( Border(..)
  , Spacing
  , decWindowSpacing
  , incWindowSpacing
  , spacingRaw
  , toggleWindowSpacingEnabled
  )
import XMonad.Layout.Tabbed (Theme(..), shrinkText, tabbed)

import XMonad.Prompt
import XMonad.Prompt.ConfirmPrompt (confirmPrompt)
import XMonad.Prompt.FuzzyMatch (fuzzyMatch, fuzzySort)
import XMonad.Prompt.Man (manPrompt)
import XMonad.Prompt.Window (WindowPrompt(BringCopy), allWindows, windowPrompt)

import XMonad.Util.ClickableWorkspaces
import XMonad.Util.EZConfig (additionalKeysP, removeKeysP)
import XMonad.Util.Hacks
  ( trayerPaddingXmobarEventHook
  , windowedFullscreenFixEventHook
  )
import XMonad.Util.Loggers (logTitles)
import XMonad.Util.NamedScratchpad
  ( NamedScratchpad(NS)
  , customFloating
  , namedScratchpadAction
  , namedScratchpadManageHook
  , scratchpadWorkspaceTag
  )
import XMonad.Util.SpawnOnce (spawnOnce)

-- { Constants & Shared Helpers }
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

-- { Main }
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
           (clickablePP
              =<< copiesPP (xmobarColor colorBlue "" . wrap "^" " ") myXmobarPP))
        defToggleStrutsKey
    . docks
    $ myConfig `additionalKeysP` myKeys

myConfig =
  def
    { modMask = mod4Mask
    , layoutHook = myLayout
    , manageHook = myManageHook <> namedScratchpadManageHook myScratchpads
    , handleEventHook =
        windowedFullscreenFixEventHook <> trayerPaddingXmobarEventHook
    , startupHook = myStartupHook
    , workspaces = myWorkspaces
    , terminal = myTerminal
    , logHook = myLogHook
    , borderWidth = 5
    , normalBorderColor = colorInactive
    , focusedBorderColor = colorActive
    }

myLogHook :: X ()
myLogHook = do
  showWNameLogHook mySWNConfig
  refocusLastLogHook
  updatePointer (0.5, 0.7) (0, 0)

-- { Prompts, Bars & Popups }
normalPromptCfg :: XPConfig
normalPromptCfg =
  def
    { bgColor = colorBgMain
    , fgColor = colorFgMain
    , fgHLight = colorFgMain
    , bgHLight = colorBgCompletion
    , borderColor = colorBgDim
    , font = myFont
    , alwaysHighlight = True
    , height = 28
    , position = Top
    , promptBorderWidth = 1
    , historySize = 50
    , historyFilter = deleteAllDuplicates
    , maxComplRows = Just 5
    , maxComplColumns = Just 1
    , promptKeymap =
        M.fromList [((controlMask, xK_u), killBefore)]
          `M.union` emacsLikeXPKeymap
    , complCaseSensitivity = CaseInSensitive
    , searchPredicate = fuzzyMatch
    , sorter = fuzzySort
    , completionKey = (controlMask, xK_n)
    , prevCompletionKey = (controlMask, xK_p)
    }

confirmPromptCfg :: XPConfig
confirmPromptCfg =
  def
    { bgColor = colorRed
    , fgColor = colorWhite
    , borderColor = colorRed
    , font = myFont
    , height = 28
    , position = Top
    , promptBorderWidth = 1
    }

topBarConfig =
  def
    { activeColor = colorWhite
    , activeBorderColor = colorFgMain
    , activeTextColor = colorFgMain
    , inactiveColor = colorBgInactive
    , inactiveBorderColor = colorBgInactive
    , inactiveTextColor = colorFgDim
    , urgentColor = colorRed
    , urgentBorderColor = colorRed
    , urgentTextColor = colorWhite
    , decoHeight = 22
    , fontName = "xft:Iosevka:weight=bold:size=11.25:antialias=true;3"
    }

mySWNConfig =
  def
    { swn_font = "xft:Iosevka:weight=bold:size=31.25:antialias=true"
    , swn_bgcolor = colorActive
    , swn_color = colorWhite
    , swn_fade = 1
    }

-- { Layouts }
myLayout =
  avoidStruts
    $ onWorkspaces ["1", "8", "9"] (tabs ||| tiled)
    $ tiled ||| tabs ||| mtile ||| hacking
  where
    mtile = setName "Mtall" $ Mirror tiled
    tabs = setName "Tabs" $ smartBorders (tabbed shrinkText topBarConfig)
    hacking = setName "Hacking" . magnify 1.1 (NoMaster 3) True $ tiled
    tiled =
      setName "Tall"
        $ smartBorders
        $ maximizeWithPadding 1
        $ myScreenSpacing 3
        $ ResizableTall 1 (3 / 100) (1 / 2) []

myScreenSpacing :: Integer -> l a -> ModifiedLayout Spacing l a
myScreenSpacing i = spacingRaw True (Border i i i i) True (Border 0 0 0 0) False

setName :: String -> l a -> ModifiedLayout Rename l a
setName n = renamed [Replace n]

-- { Scratchpads & Window Actions }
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

toggleShiftDynamic :: [WorkspaceId] -> X ()
toggleShiftDynamic skips = do
  ws <- gets (W.workspaces . windowset)
  cur <- gets (W.currentTag . windowset)
  case [W.tag w | w <- ws, W.tag w `notElem` skips, W.tag w /= cur] of
    [] -> pure ()
    (x:_) -> toggleOrDoSkip skips viewShift x

windowCount :: X (Maybe String)
windowCount = do
  ws <- gets windowset
  let totalCount = length (W.integrate' (W.stack (W.workspace (W.current ws))))
  hiddenCount <- hiddenCountCurrent
  pure . Just
    $ case (totalCount > 0, hiddenCount > 0) of
        (False, False) -> ""
        (True, False) -> show totalCount
        (False, True) -> "+" ++ show hiddenCount
        (True, True) -> show totalCount ++ ", +" ++ show hiddenCount

myFocusMaster :: X ()
myFocusMaster =
  withWindowSet $ \wset ->
    case W.index wset of
      (x:_)
        | Just x == W.peek wset -> toggleFocus
      _ -> windows W.focusMaster

-- | Kills focused window; for copies, kills only the copy.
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
  , ("M-<Home>", namedScratchpadAction myScratchpads "ncmpcpp")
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
  ]
    ++ easyMotionKeys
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
    easyMotionCfg col =
      def
        { txtCol = col
        , cancelKey = xK_Escape
        , emFont = "xft:Iosevka:weight=bold:pixelsize=40:antialias=true"
        , overlayF = textSize
        }
    easyMotionKeys =
      [ ( "M-o o"
        , selectWindow (easyMotionCfg "Green")
            >>= (`whenJust` (windows . W.focusWindow)))
      , ( "M-o M-o"
        , selectWindow (easyMotionCfg "Green")
            >>= (`whenJust` (windows . W.focusWindow)))
      , ( "M-o x"
        , selectWindow (easyMotionCfg "Red") >>= (`whenJust` killWindow))
      , ( "M-o M-x"
        , selectWindow (easyMotionCfg "Red") >>= (`whenJust` killWindow))
      ]

-- { Status Bar }
myXmobarPP :: PP
myXmobarPP =
  filterOutWsPP excludedWS
    $ def
        { ppSep = colorize colorBgDim " | "
        , ppTitleSanitize = xmobarStrip
        , ppCurrent = xmobarColor colorWhite colorActive . wrap " " " "
        , ppVisible = colorize colorYellow . wrap "(" ")"
        , ppHidden = wrap " " " "
        , ppHiddenNoWindows = const ""
        , ppUrgent = xmobarColor colorWhite colorWhite . wrap " " " "
        , ppLayout = wrap " " " " . colorize colorFgInactive
        , ppOrder = \(ws:l:_:ex) -> [ws, l] ++ ex
        , ppExtras =
            [formattedWindowCount, logTitles formatFocused formatUnfocused]
        }
  where
    colorize c = xmobarColor c ""
    formatFocused = wrap " " " " . ppWindow
    formatUnfocused = const ""
    formattedWindowCount = fmap (fmap (colorize colorFgInactive)) windowCount
    ppWindow =
      xmobarRaw
        . (\w ->
             if null w
               then "untitled"
               else w)
        . shorten 30

-- { Rules & Startup }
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
  where
    halfRect = doRectFloat (W.RationalRect (1 % 4) (1 % 4) (1 % 2) (1 % 2))
    viewShiftHook = doF . liftM2 (.) W.greedyView W.shift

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
