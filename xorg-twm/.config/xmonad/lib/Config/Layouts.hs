module Config.Layouts
  ( myLayouts
  , nextCustomLayout
  , prevCustomLayout
  ) where

import Colors.Current
import Control.Monad (when)
import Data.List (elemIndex)
import qualified Data.Map as M
import XMonad
import XMonad.Hooks.ManageDocks (avoidStruts)
import XMonad.Layout.LayoutCombinators (JumpToLayout(..), (|||))
import XMonad.Layout.LayoutModifier (ModifiedLayout)
import XMonad.Layout.Magnifier (MagnifyThis(NoMaster), magnify)
import XMonad.Layout.Maximize (maximizeWithPadding)
import XMonad.Layout.NoBorders (smartBorders)
import XMonad.Layout.PerWorkspace (onWorkspaces)
import XMonad.Layout.Renamed (Rename(Replace), renamed)
import XMonad.Layout.ResizableTile (ResizableTall(..))
import XMonad.Layout.SimplestFloat (simplestFloat)
import XMonad.Layout.Spacing (Border(..), Spacing, spacingRaw)
import XMonad.Layout.Tabbed (Theme(..), shrinkText, tabbed)
import qualified XMonad.StackSet as W

myScreenSpacing :: Integer -> l a -> ModifiedLayout Spacing l a
myScreenSpacing i = spacingRaw True (Border i i i i) True (Border 0 0 0 0) False

setName :: String -> l a -> ModifiedLayout Rename l a
setName n = renamed [Replace n]

myTiled =
  setName "Tall"
    $ smartBorders
    $ maximizeWithPadding 1
    $ myScreenSpacing 3
    $ ResizableTall 1 (3 / 100) (1 / 2) []

myMirrorTiled =
  setName "Mtall"
    $ smartBorders
    $ maximizeWithPadding 1
    $ myScreenSpacing 3
    $ Mirror
    $ ResizableTall 1 (3 / 100) (1 / 2) []

myTabs = setName "Tabs" $ smartBorders $ tabbed shrinkText topBarConfig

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

myHacking = setName "Hacking" $ magnify 1.1 (NoMaster 3) True myTiled

myFloats = setName "Floats" $ smartBorders simplestFloat

myMonocle = setName "Monocle" $ smartBorders Full

myLayouts =
  avoidStruts
    $ onWorkspaces ["1", "8", "9"] (myTabs ||| myFloats ||| myTiled)
    $ myTiled
        ||| myTabs
        ||| myMirrorTiled
        ||| myHacking
        ||| myFloats
        ||| myMonocle

workspaceLayoutNames :: M.Map WorkspaceId [String]
workspaceLayoutNames =
  M.fromList
    [ ("1", ["Tabs", "Floats", "Tall"])
    , ("8", ["Tabs", "Floats", "Tall"])
    , ("9", ["Tabs", "Floats", "Tall"])
    ]

defaultLayoutNames :: [String]
defaultLayoutNames = ["Tall", "Tabs", "Mtall", "Hacking", "Floats"]

layoutsForWorkspace :: WorkspaceId -> [String]
layoutsForWorkspace ws =
  M.findWithDefault defaultLayoutNames ws workspaceLayoutNames

stepLayout :: Int -> X ()
stepLayout delta = do
  ws <- gets (W.tag . W.workspace . W.current . windowset)
  curDesc <- gets (description . W.layout . W.workspace . W.current . windowset)
  let names = layoutsForWorkspace ws
      n = length names
  when (n > 0) $ do
    let idx =
          case elemIndex curDesc names of
            Just i -> i
            Nothing -> 0
        target = names !! ((idx + delta) `mod` n)
    sendMessage (JumpToLayout target)

nextCustomLayout :: X ()
nextCustomLayout = stepLayout 1

prevCustomLayout :: X ()
prevCustomLayout = stepLayout (-1)
