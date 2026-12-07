{-# LANGUAGE DeriveDataTypeable #-}

module Ukiran.HidingWindow
  ( HiddenMap(..)
  , hiddenWorkspace
  , hiddenTag
  , hideFocusedWindow
  , unhideLastWindow
  , hiddenCountCurrent
  , hiddenCountFor
  , isWindowHidden
  , syncHiddenTags
  ) where

import qualified Data.Map.Strict as M
import qualified XMonad as X
import XMonad (Window, WorkspaceId, X, gets, refresh, windows)
import XMonad.Actions.TagWindows (addTag, delTag)
import qualified XMonad.StackSet as W
import qualified XMonad.Util.ExtensibleState as XS

-- | Dedicated workspace where hidden windows live so they stay out of active
-- layouts.
hiddenWorkspace :: WorkspaceId
hiddenWorkspace = "__hidden"

-- | Tag applied to windows managed by this module.
hiddenTag :: String
hiddenTag = "hidden"

-- | Persistent per-workspace LIFO stack of hidden windows: workspace -> [Window]
newtype HiddenMap = HiddenMap
  { unHiddenMap :: M.Map WorkspaceId [Window]
  } deriving (Eq, Show, Read)

instance X.ExtensionClass HiddenMap where
  initialValue = HiddenMap M.empty
  extensionType = X.PersistentExtension

-- | Remove any Window IDs that no longer exist in XMonad's current WindowSet.
pruneStaleWindows :: W.StackSet i l Window s sd -> HiddenMap -> HiddenMap
pruneStaleWindows ws (HiddenMap m) =
  let liveWins = W.allWindows ws
      cleanList = filter (`elem` liveWins)
   in HiddenMap (M.map cleanList m)

-- | Hide the currently focused window: tag it, push it onto the current
-- workspace's stack, and shift it to `hiddenWorkspace`.
hideFocusedWindow :: X ()
hideFocusedWindow = do
  ws <- gets X.windowset
  case W.peek ws of
    Nothing -> return ()
    Just win -> do
      let curWs = W.currentTag ws
      -- Do nothing if already on the hidden workspace.
      if curWs == hiddenWorkspace
        then return ()
        else do
          addTag hiddenTag win
          XS.modify $ \st ->
            let HiddenMap m = pruneStaleWindows ws st
                existing = M.findWithDefault [] curWs m
                updatedStack = win : filter (/= win) existing
             in HiddenMap (M.insert curWs updatedStack m)
                -- Avoid duplicate entries if win was somehow already present.
          windows (W.shift hiddenWorkspace)
          refresh

-- | Pop and restore the most recently hidden window for the current workspace
unhideLastWindow :: X ()
unhideLastWindow = do
  ws <- gets X.windowset
  let curWs = W.currentTag ws
  initialHidden <- XS.get
  let HiddenMap m = pruneStaleWindows ws initialHidden
  case M.lookup curWs m of
    Nothing -> return ()
    Just [] -> return ()
    Just (win:rest) -> do
      XS.put (HiddenMap (M.insert curWs rest m))
      delTag hiddenTag win
      -- Move `win` from `hiddenWorkspace` to `curWs` and focus it.
      windows $ \s ->
        let shifted = W.shiftWin curWs win s
         in W.focusWindow win shifted
      refresh

-- | Number of live hidden windows recorded for the current workspace.
hiddenCountCurrent :: X Int
hiddenCountCurrent = do
  ws <- gets X.windowset
  hiddenCountFor (W.currentTag ws)

-- | Number of live hidden windows recorded for a specific workspace.
hiddenCountFor :: WorkspaceId -> X Int
hiddenCountFor wsId = do
  ws <- gets X.windowset
  st <- XS.get
  let HiddenMap m = pruneStaleWindows ws st
  return (length (M.findWithDefault [] wsId m))

-- | Check whether a window is currently tracked as hidden in `HiddenMap`.
isWindowHidden :: Window -> X Bool
isWindowHidden win = do
  ws <- gets X.windowset
  st <- XS.get
  let HiddenMap m = pruneStaleWindows ws st
      allTracked = concat (M.elems m)
  return (win `elem` allTracked)

-- | Reconcile `hiddenTag` with the persisted `HiddenMap` after pruning closed
-- windows.
syncHiddenTags :: X ()
syncHiddenTags = do
  ws <- gets X.windowset
  st <- XS.get
  let cleaned@(HiddenMap m) = pruneStaleWindows ws st
      trackedSet = concat (M.elems m)
  XS.put cleaned
  mapM_
    (\w ->
       if w `elem` trackedSet
         then addTag hiddenTag w
         else delTag hiddenTag w)
    (W.allWindows ws)
