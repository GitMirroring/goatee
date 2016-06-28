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

-- | General GTK utilities that don't exist in the Gtk2Hs.
--
-- TODO Remove this module; these GTK+ helpers shouldn't be needed for Qt.
module Game.Goatee.Ui.Qt.Utils (
  spinBoxGetValueAsBigfloat,
  --onEntryChange,
  --textViewConfigure
  ) where

#if !MIN_VERSION_base(4,8,0)
import Control.Applicative ((<$>))
#endif
import Control.Monad (void, when)
import qualified Game.Goatee.Common.Bigfloat as BF
import Game.Goatee.Ui.Qt.Latch
import Graphics.UI.Qtah.Signal (connect_)
import qualified Graphics.UI.Qtah.Widgets.QDoubleSpinBox as QDoubleSpinBox
import qualified Graphics.UI.Qtah.Widgets.QTextEdit as QTextEdit

-- | Retrieves the current value of a spin box as a 'BF.Bigfloat' that's
-- rounded to the number of digits the spin box is configured for.
spinBoxGetValueAsBigfloat :: QDoubleSpinBox.QDoubleSpinBox -> IO BF.Bigfloat
spinBoxGetValueAsBigfloat = fmap BF.fromDouble . QDoubleSpinBox.value

-- TODO(Qt) REMOVEME
---- | Registers a handler to be called when the value contained in the entry's
---- buffer changes.  The handler is called with the new value.
--onEntryChange :: QTextEdit.QTextEditPtr this
--              => this
--              -> (String -> IO ())
--              -> IO ()
--onEntryChange textEdit onViewChange = do
--  latch <- newLatch
--  connect_ buffer QTextEdit.textChanged $ whenLatchOff latch $
--    QTextEdit.toPlainText textEdit >>= onViewChange
--  void $ on entry editableChanged runHandler
--  let setValue value = do
--        oldValue <- QTextEdit.toPlainText textEdit
--        when (value /= oldValue) $ do
--          withLatchOn latch $ QTextEdit.setPlainText textEdit value
--          
