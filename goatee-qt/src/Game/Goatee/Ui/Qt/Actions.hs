-- This file is part of Goatee.
--
-- Copyright 2014-2016 Bryan Gardiner
--
-- Goatee is free software: you can redistribute it and/or modify
-- it under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- Goatee is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with Goatee.  If not, see <http://www.gnu.org/licenses/>.

{-# LANGUAGE CPP #-}

-- | GTK+ 'Action' definitions.
module Game.Goatee.Ui.Qt.Actions (
  Actions,
  create,
  destroy,
  myFileNew9Action,
  myFileNew13Action,
  myFileNew19Action,
  myFileNewCustomAction,
  myFileOpenAction,
  myFileSaveAction,
  myFileSaveAsAction,
  myFileCloseAction,
  myFileQuitAction,
  myEditCutNodeAction,
  myEditCopyNodeAction,
  myEditPasteNodeAction,
  myGamePassAction,
  myGameVariationsChildAction,
  myGameVariationsCurrentAction,
  myGameVariationsBoardMarkupOnAction,
  myGameVariationsBoardMarkupOffAction,
  myToolActions,
  myViewHighlightCurrentMovesAction,
  myViewStonesRegularModeAction,
  myViewStonesOneColorModeAction,
  myViewStonesBlindModeAction,
  myHelpKeyBindingsAction,
  myHelpAboutAction,
  ) where

#if !MIN_VERSION_base(4,8,0)
import Control.Applicative ((<$>))
#endif
import Control.Monad (forM, unless, void, when)
import qualified Data.Foldable as F
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Map as Map
import Data.Map (Map)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Foreign.Hoppy.Runtime (on, withScopedPtr)
import Game.Goatee.Ui.Qt.Common
import Game.Goatee.Ui.Qt.Utils
import Game.Goatee.Lib.Board
import Game.Goatee.Lib.Monad hiding (on)
import Game.Goatee.Lib.Property
import Game.Goatee.Lib.Types
import qualified Graphics.UI.Qtah.Widgets.QAbstractSlider as QAbstractSlider
import qualified Graphics.UI.Qtah.Widgets.QAction as QAction
import qualified Graphics.UI.Qtah.Widgets.QActionGroup as QActionGroup
import qualified Graphics.UI.Qtah.Widgets.QBoxLayout as QBoxLayout
import qualified Graphics.UI.Qtah.Widgets.QDial as QDial
import qualified Graphics.UI.Qtah.Widgets.QDialog as QDialog
import qualified Graphics.UI.Qtah.Widgets.QDialogButtonBox as QDialogButtonBox
import qualified Graphics.UI.Qtah.Widgets.QDoubleValidator as QDoubleValidator
import qualified Graphics.UI.Qtah.Widgets.QGridLayout as QGridLayout
import qualified Graphics.UI.Qtah.Widgets.QLayout as QLayout
import qualified Graphics.UI.Qtah.Widgets.QWidget as QWidget
import qualified Graphics.UI.Qtah.Widgets.QVBoxLayout as QVBoxLayout
import System.Glib (stringToGlib)

data Actions ui = Actions
  { myUi :: ui
  , myState :: ViewState
  , myFileNew9Action :: QAction.QAction
  , myFileNew13Action :: QAction.QAction
  , myFileNew19Action :: QAction.QAction
  , myFileNewCustomAction :: QAction.QAction
  , myFileOpenAction :: QAction.QAction
  , myFileSaveAction :: QAction.QAction
  , myFileSaveAsAction :: QAction.QAction
  , myFileCloseAction :: QAction.QAction
  , myFileQuitAction :: QAction.QAction
  , myEditCutNodeAction :: QAction.QAction
  , myEditCopyNodeAction :: QAction.QAction
  , myEditPasteNodeAction :: QAction.QAction
  , myGamePassAction :: QAction.QAction
  , myGameVariationsChildAction :: QAction.QAction
  , myGameVariationsCurrentAction :: QAction.QAction
  , myGameVariationsBoardMarkupOnAction :: QAction.QAction
  , myGameVariationsBoardMarkupOffAction :: QAction.QAction
  , myToolActions :: QActionGroup.QActionGroup
  , myToolActionMap :: Map ToolType QAction.QAction
  , mySomeToolAction :: QAction.QAction
    -- ^ An arbitrary action in the 'myToolActions' group.
  , myViewHighlightCurrentMovesAction :: QAction.QAction
  , myViewStonesRegularModeAction :: QAction.QAction
  , myViewStonesOneColorModeAction :: QAction.QAction
  , myViewStonesBlindModeAction :: QAction.QAction
  , myHelpKeyBindingsAction :: QAction.QAction
  , myHelpAboutAction :: QAction.QAction
  , myModesChangedHandler :: IORef (Maybe Registration)
  }

instance UiCtrl go ui => UiView go ui (Actions ui) where
  viewName = const "Actions"
  viewCtrl = myUi
  viewState = myState
  viewUpdate = update

create :: UiCtrl go ui => ui -> IO (Actions ui)
create ui = do
  let toolTypes = enumFrom minBound
  modes <- readModes ui

  owner <- getMainWindow ui

  -- File actions.
  fileNew9Action <- QAction.newWithText owner "New &9x9 board"
  on fileNew9Action QAction.triggeredSignal $ const $ void $ openNewBoard (Just ui) (Just (9, 9))

  fileNew13Action <- QAction.newWithText owner "New 1&3x13 board"
  on fileNew13Action QAction.triggeredSignal $ const $ void $ openNewBoard (Just ui) (Just (13, 13))

  fileNew19Action <- QAction.newWithText owner "New &19x19 board"
  on fileNew19Action QAction.triggeredSignal $ const $ void $ openNewBoard (Just ui) (Just (19, 19))

  fileNewCustomAction <- QAction.newWithText owner "New &custom board..."
  on fileNewCustomAction QAction.triggeredSignal $ withScopedPtr QDialog.new $ \dialog -> do
    QWidget.setWindowTitle dialog "New custom board"

    dialogBox <- QVBoxLayout.new
    controlsBox <- QGridLayout.new
    buttonsBox <- QDialogButtonBox.new
    QWidget.setLayout dialog dialogBox
    QLayout.addLayout dialogBox controlsBox
    QBoxLayout.addSpacing 10
    QLayout.addWidget dialogBox buttonsBox

    -- SGF only supports boards up to 'boardSizeMax', but Goatee works fine with
    -- larger boards.  The spinner wants an upper bound, so let's at least set
    -- something that isn't too outrageous along a single dimension.
    let arbitraryUpperLimit = 1000
        makeSpinButton lower upper = do
          spin <- QDial.new
          QAbstractSlider.setMinimum spin lower
          QAbstractSlider.setMaximum spin upper
          return spin
        makeBoardSizeSpinButton = makeSpinButton boardSizeMin arbitraryUpperLimit

    widthLabel <- QLabel.newWithText "&Width"
    widthSpin <- makeBoardSizeSpinButton
    QLabel.setBuddy widthLabel widthSpin
    QGridLayout.addWidget controlsBox widthLabel 0 0
    QGridLayout.addWidget controlsBox widthSpin 0 1

    heightLabel <- QLabel.newWithText "&Height"
    heightSpin <- makeBoardSizeSpinButton
    QLabel.setBuddy heightLabel heightSpin
    QGridLayout.addWidget controlsBox heightLabel 1 0
    QGridLayout.addWidget controlsBox heightSpin 1 1

    handicapLabel <- QLabel.newWithText "H&andicap"
    handicapSpin <- makeSpinButton 0 9
    QLabel.setBuddy handicapLabel handicapSpin
    QGridLayout.addWidget controlsBox handicapLabel 2 0
    QGridLayout.addWidget controlsBox handicapSpin 2 1

    komiLabel <- QLabel.newWithText "&Komi"
    komiEdit <- QLineEdit.new
    komiValidator <- QDoubleValidator.newWithRange (-1000) 1000 1
    QLabel.setBuddy komiLabel komiEdit
    QLineEdit.setText komiEdit "0"
    QLineEdit.setValidator komiEdit komiValidator
    QGridLayout.addWidget controlsBox komiLabel 3 0
    QGridLayout.addWidget controlsBox komiEdit 3 1

    okButton <-
      QDialogButtonBox.addStandardButton buttonBox QDialogButtonBox.StandardButton_Ok
    cancelButton <-
      QDialogButtonBox.addStandardButton buttonBox QDialogButtonBox.StandardButton_Cancel
    QPushButton.setDefault okButton True

    QAbstractSlider.setValue widthSpin $ fromIntegral boardSizeDefault
    QAbstractSlider.setValue heightSpin $ fromIntegral boardSizeDefault

    response <- QDialog.exec dialog
    width <- QAbstractSlider.value widthSpin
    height <- QAbstractSlider.value heightSpin
    handicap <- QAbstractSlider.value handicapSpin
    -- TODO Don't just 'read' here.
    komi <- BF.fromDouble . read <$> QLineEdit.text komiEdit
    when (response == QDialog.DialogCode_Accepted) $ do
      ui' <- openNewBoard (Just ui) (Just (width, height))
      when (komi /= 0) $ doUiGo ui' $ putProperty $ KM komi
      when (handicap > 0) $ do
        -- If the board size + handicap configuration is known, then set up the
        -- board for the handicap, otherwise, leave the user to do it.
        --
        -- TODO If the configuration is unknown and handicap >= 2, then maybe
        -- set HA at least, anyway?
        let stones = fromMaybe [] $ handicapStones width height handicap
        unless (null stones) $ do
          doUiGo ui' $ do
            putProperty $ HA handicap
            putProperty $ AB $ coords stones
            putProperty $ PL White
          setDirty ui' False

  fileOpenAction <- QAction.newWithText owner "&Open file..."
  on fileOpenAction QAction.triggeredSignal $ const $ fileOpen ui

  fileSaveAction <- QAction.newWithText owner "&Save file"
  on fileSaveAction QAction.triggeredSignal $ const $ void $ fileSave ui

  fileSaveAsAction <- QAction.newWithText owner "Sa&ve file as..."
  on fileSaveAsAction QAction.triggeredSignal $ const $ void $ fileSaveAs ui

  fileCloseAction <- QAction.newWithText owner "&Close"
  on fileCloseAction QAction.triggeredSignal $ const $ void $ fileClose ui

  fileQuitAction <- QAction.newWithText owner "&Quit"
  on fileQuitAction QAction.triggeredSignal $ const $ void $ fileQuit ui

  -- Edit actions.
  editCutNodeAction <- QAction.newWithText owner "Cut current node"
  on editCutNodeAction QAction.triggeredSignal $ const $ editCutNode ui

  editCopyNodeAction <- QAction.newWithText owner "Copy current node"
  on editCopyNodeAction QAction.triggeredSignal $ const $ editCopyNode ui

  editPasteNodeAction <- QAction.newWithText owner "Paste node as child"
  on editPasteNodeAction QAction.triggeredSignal $ const $ editPasteNode ui

  -- Game actions.
  gamePassAction <- QAction.newWithText owner "&Pass"
  on gamePassAction QAction.triggeredSignal $ const $ playAt ui Nothing

  gameVariationsWhichActionGroup <- QActionGroup.new owner
  gameVariationsChildAction <-
    QActionGroup.addNewAction gameVariationsWhichActionGroup "&Child variations"
  -- TODO Use status tips instead?
  QAction.setCheckable gameVariationsChildAction True
  QAction.setToolTip gameVariationsChildAction "Show children node as variations"
  gameVariationsCurrentAction <-
    QActionGroup.addNewAction gameVariationsWhichActionGroup "C&urrent variations"
  QAction.setCheckable gameVariationsCurrentAction True
  QAction.setToolTip gameVariationsCurrentAction "Show variations of the current node"

  gameVariationsToggleActionGroup <- QActionGroup.new owner
  gameVariationsBoardMarkupOnAction <-
    QActionGroup.addNewAction gameVariationsToggleActionGroup "&Show on board"
  QAction.setCheckable gameVariationsBoardMarkupOnAction True
  QAction.setToolTip gameVariationsBoardMarkupOnAction "Show move variations on the board"
  gameVariationsBoardMarkupOffAction <-
    QActionGroup.addNewAction gameVariationsToggleActionGroup "&Hide on board"
  QAction.setCheckable gameVariationsBoardMarkupOffAction True
  QAction.setToolTip gameVariationsBoardMarkupOffAction "Hide move variations on the board"

  on gameVariationsChildAction QAction.toggledSignal $ \checked -> when checked $
    doUiGo ui $ modifyVariationMode $ \mode -> mode { variationModeSource = ShowChildVariations }
  on gameVariationsCurrentAction QAction.toggledSignal $ \checked -> when checked $
    doUiGo ui $ modifyVariationMode $ \mode -> mode { variationModeSource = ShowCurrentVariations }

  on gameVariationsBoardMarkupOnAction QAction.toggledSignal $ \checked -> when checked $ do
    doUiGo ui $ modifyVariationMode $ \mode -> mode { variationModeBoardMarkup = True }
  on gameVariationsBoardMarkupOffAction QAction.toggledSignal $ \checked -> when checked $ do
    doUiGo ui $ modifyVariationMode $ \mode -> mode { variationModeBoardMarkup = False }

  -- Tool actions.
  toolActions <- QActionGroup.new owner
  toolActionMap <- fmap Map.fromList $ forM toolTypes $ \toolType -> do
    AnyTool tool <- findTool ui toolType
    toolAction <- QActionGroup.addNewAction $ toolLabel tool
    QAction.setCheckable toolAction True
    on toolAction QAction.toggledSignal $ \checked -> when checked $ setTool ui toolType
    return (toolType, toolAction)

  -- View actions.
  viewHighlightCurrentMovesAction <- QAction.newWithText owner "Highlight &current moves"
  QAction.setCheckable viewHighlightCurrentMovesAction True
  on viewHighlightCurrentMovesAction QAction.toggledSignal $ \checked ->
    modifyModes ui $ \modes -> return modes { uiHighlightCurrentMovesMode = checked }

  viewStonesActionGroup <- QActionGroup.new owner
  viewStonesRegularModeAction <- QActionGroup.addNewAction viewStonesActionGroup "_Regular"
  QAction.setCheckable viewStonesRegularModeAction True
  QAction.setTooltip viewStonesRegularModeAction "Regular Go: Render stones on the board normally."
  viewStonesOneColorModeAction <- QActionGroup.addNewAction viewStonesActionGroup "&One-color"
  QAction.setCheckable viewStonesOneColorModeAction True
  QAction.setTooltip viewStonesOneColorModeAction
    "One-color Go: Both players use the same color stones."
  viewStonesBlindModeAction <- QActionGroup.addNewAction viewStonesActionGroup "_Blind"
  QAction.setCheckable viewStonesBlindModeAction True
  QAction.setTooltip viewStonesBlindModeAction "Blind Go: No stones are visible on the board."

  on viewStonesRegularModeAction QAction.toggledSignal $ \checked ->
    when checked $ modifyModes ui $ \modes ->
    return modes { uiViewStonesMode = ViewStonesRegularMode }
  on viewStonesOneColorModeAction QAction.toggledSignal $ \checked ->
    when checked $ modifyModes ui $ \modes ->
    return modes { uiViewStonesMode = ViewStonesOneColorMode }
  on viewStonesBlindModeAction QAction.toggledSignal $ \checked ->
    when checked $ modifyModes ui $ \modes ->
    return modes { uiViewStonesMode = ViewStonesBlindMode }

  -- Help actions.
  helpKeyBindingsAction <- QAction.newWithText owner "&Key bindings"
  on helpKeyBindingsAction QAction.triggeredSignal $ const $ helpKeyBindings ui

  helpAboutAction <- QAction.newWithText owner "&About"
  on helpAboutAction QAction.triggeredSignal $ const $ helpAbout ui

  -- TODO Don't need this now?
  --actionActivate =<<
  --  fmap (fromMaybe $ error $ "Could not find the initial tool " ++ show initialToolType ++ ".")
  --       (actionGroupGetAction toolActions $ show initialToolType)

  state <- viewStateNew
  modesChangedHandler <- newIORef Nothing

  let me = Actions
        { myUi = ui
        , myState = state
        , myFileNew9Action = fileNew9Action
        , myFileNew13Action = fileNew13Action
        , myFileNew19Action = fileNew19Action
        , myFileNewCustomAction = fileNewCustomAction
        , myFileOpenAction = fileOpenAction
        , myFileSaveAction = fileSaveAction
        , myFileSaveAsAction = fileSaveAsAction
        , myFileCloseAction = fileCloseAction
        , myFileQuitAction = fileQuitAction
        , myEditCutNodeAction = editCutNodeAction
        , myEditCopyNodeAction = editCopyNodeAction
        , myEditPasteNodeAction = editPasteNodeAction
        , myGamePassAction = gamePassAction
        , myGameVariationsChildAction = gameVariationsChildAction
        , myGameVariationsCurrentAction = gameVariationsCurrentAction
        , myGameVariationsBoardMarkupOnAction = gameVariationsBoardMarkupOnAction
        , myGameVariationsBoardMarkupOffAction = gameVariationsBoardMarkupOffAction
        , myToolActions = toolActions
        , myToolActionMap = toolActionMap
        , mySomeToolAction = someToolAction
        , myViewHighlightCurrentMovesAction = viewHighlightCurrentMovesAction
        , myViewStonesRegularModeAction = viewStonesRegularModeAction
        , myViewStonesOneColorModeAction = viewStonesOneColorModeAction
        , myViewStonesBlindModeAction = viewStonesBlindModeAction
        , myHelpKeyBindingsAction = helpKeyBindingsAction
        , myHelpAboutAction = helpAboutAction
        , myModesChangedHandler = modesChangedHandler
        }

  initialize me
  return me

initialize :: UiCtrl go ui => Actions ui -> IO ()
initialize me = do
  let ui = myUi me
  register me
    [ AnyEvent navigationEvent
    , AnyEvent variationModeChangedEvent
    ]
  writeIORef (myModesChangedHandler me) =<<
    fmap Just (registerModesChangedHandler ui "Actions" $ \_ _ -> update me)
  update me

destroy :: UiCtrl go ui => Actions ui -> IO ()
destroy me = do
  let ui = myUi me
  F.mapM_ (unregisterModesChangedHandler ui) =<< readIORef (myModesChangedHandler me)
  viewDestroy me

update :: UiCtrl go ui => Actions ui -> IO ()
update me = do
  cursor <- readCursor $ myUi me
  modes <- readModes $ myUi me

  -- Update the sensitivity of the "Edit > Cut node" action.
  QAction.setEnabled (myEditCutNodeAction me) $ isJust $ cursorParent cursor

  QAction.setChecked (myViewHighlightCurrentMovesAction me) $
    uiHighlightCurrentMovesMode modes

  let viewStonesAction = case uiViewStonesMode modes of
        ViewStonesRegularMode -> myViewStonesRegularModeAction me
        ViewStonesOneColorMode -> myViewStonesOneColorModeAction me
        ViewStonesBlindMode -> myViewStonesBlindModeAction me
  QAction.setChecked viewStonesAction True

  updateVariationModeActions me cursor
  updateToolActions me

-- | Updates the selection variation mode radio actions.
updateVariationModeActions :: Actions ui -> Cursor -> IO ()
updateVariationModeActions me cursor = do
  let new = rootInfoVariationMode $ gameInfoRootInfo $ boardGameInfo $
            cursorBoard cursor
      newSource = fromEnum $ variationModeSource new
      newBoardMarkup = fromEnum $ variationModeBoardMarkup new
      sourceAction = case newSource of
        ShowChildVariations -> myGameVariationsChildAction me
        ShowCurrentVariations -> myGameVariationsCurrentAction me
      boardMarkupAction = case newBoardMarkup of
        True -> myGameVariationsBoardMarkupOnAction me
        False -> myGameVariationsBoardMarkupOffAction me

  QAction.setChecked sourceAction True
  QAction.setChecked boardMarkupAction True

-- | Updates the active tool radio action.
updateToolActions :: UiCtrl go ui => Actions ui -> IO ()
updateToolActions me = do
  let ui = myUi me
  toolType <- uiToolType <$> readModes ui
  case Map.lookup toolType $ myToolActionMap me of
    Just toolAction -> QAction.setChecked toolAction True
