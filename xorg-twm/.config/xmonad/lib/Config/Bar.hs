module Config.Bar
  ( makeXmobarPP
  , myXmobarPP
  ) where

import Colors.Current
import Config.Constants (excludedWS)
import Ukiran.HidingWindow (hiddenCountCurrent)
import XMonad
import XMonad.Actions.CopyWindow (copiesPP)
import XMonad.Hooks.StatusBar.PP
  ( PP(..)
  , filterOutWsPP
  , shorten
  , wrap
  , xmobarColor
  , xmobarRaw
  , xmobarStrip
  )
import qualified XMonad.StackSet as W
import XMonad.Util.ClickableWorkspaces
import XMonad.Util.Loggers (logTitles)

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

makeXmobarPP :: X PP
makeXmobarPP = do
  ppWithCopies <- copiesPP (xmobarColor colorBlue "" . wrap ":" "") myXmobarPP
  clickablePP ppWithCopies
