module Config.Prompts
  ( normalPromptCfg
  , confirmPromptCfg
  , myTermXPConfig
  , termCmdPrompt
  ) where

import Colors.Current
import Config.Constants (myFont)
import Control.Monad (unless)
import Data.Char (isSpace)
import qualified Data.Map as M
import XMonad
import XMonad.Prompt
import XMonad.Prompt.ConfirmPrompt (confirmPrompt)
import XMonad.Prompt.FuzzyMatch (fuzzyMatch, fuzzySort)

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
    , maxComplRows = Just 8
    -- , maxComplColumns = Just 1
    , promptKeymap =
        M.fromList [((controlMask, xK_u), killBefore)]
          `M.union` emacsLikeXPKeymap
    , complCaseSensitivity = CaseInSensitive
    , searchPredicate = fuzzyMatch
    , sorter = fuzzySort
    , completionKey = (controlMask, xK_n)
    , prevCompletionKey = (controlMask, xK_p)
    -- , completionKey = (0, xK_Tab)
    -- , prevCompletionKey = (shiftMask, xK_Tab)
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

myTermXPConfig :: XPConfig
myTermXPConfig =
  def
    { bgColor = colorBgMain
    , fgColor = colorFgMain
    , fgHLight = colorFgMain
    , bgHLight = colorBgCompletion
    , borderColor = colorBgDim
    , font = myFont
    , height = 28
    , position = Top
    , promptBorderWidth = 1
    , historySize = 50
    , historyFilter = deleteAllDuplicates
    , autoComplete = Nothing -- never auto-select/run a completion
    , alwaysHighlight = False -- don't highlight completion items
    }

data TermCmd =
  TermCmd
  deriving (Show)

instance XPrompt TermCmd where
  showXPrompt TermCmd = "Shell $ "

termCmdPrompt :: XPConfig -> X ()
termCmdPrompt conf =
  mkXPrompt TermCmd conf (const (return [])) $ \cmd ->
    unless (null cmd || all isSpace cmd) $ do
      term <- asks (terminal . config)
      spawn (term ++ " -e sh -c " ++ show (cmd ++ "; exec ${SHELL:-sh}"))
