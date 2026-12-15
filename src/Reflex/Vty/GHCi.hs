{-|
 - Module: Reflex.Vty.GHCi
 - Description: Vty widgets useful when building your own GHCi runner
-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Reflex.Vty.GHCi where

import Data.Foldable (toList)
import qualified Data.Map as Map
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Text.Encoding.Error (lenientDecode)
import qualified Graphics.Vty.Input as V
import Reflex.Process.GHCi
import Reflex.Vty
import qualified System.Process as P

-- | The main reflex-ghci widget
run :: String -> Maybe String -> IO ()
run cmd expr = withProcessGroups $ \groups -> mainWidget def $ initManager_ $ do
  tabNavigation
  exit' <- keyCombo (V.KChar 'c', [V.MCtrl])
  exit <- keyCombo (V.KChar 'x', [V.MCtrl])
  rec g <- ghciWatch groups (P.shell cmd) (pure $ unsafeCommand . T.encodeUtf8 . T.pack <$> expr) never reload ((() <$ exit) <> (() <$ exit') <> quit)
      -- The most recent output, newest last
      output <- foldDyn (\ls acc -> Seq.drop (Seq.length acc + length ls - outputLimit) $ acc <> Seq.fromList (toList ls)) Seq.empty $
        _repl_output $ _ghci_repl g
      (reload, quit) <- col $ do
        r <- tile (fixed 3) $ row $ do
          grout flex $ boxStatic def $ text $ current $ showActivity <$> _ghci_activity g
          grout flex $ boxStatic def $ text $ current $ summary <$> _ghci_diagnostics g
          reloadClicked <- tile flex $ button def $ text "Reload"
          quitClicked <- tile flex $ button def $ text "Quit"
          pure (reloadClicked, quitClicked)
        let scrollCfg = def
              { _scrollableConfig_startingPosition = ScrollPos_Bottom
              , _scrollableConfig_scrollToBottom = pure (Just ScrollToBottom_Maintain)
              }
        _ <- tile flex $ boxStatic def $ scrollableText scrollCfg $ showDiagnostics <$> _ghci_diagnostics g
        _ <- tile flex $ boxStatic def $ scrollableText scrollCfg $
          T.unlines . map (T.decodeUtf8With lenientDecode . _line_text) . toList <$> output
        pure r
  return $ () <$ _repl_exited (_ghci_repl g)
  where
    outputLimit = 1000
    showActivity = \case
      Activity_Loading Nothing -> "Loading"
      Activity_Loading (Just p) -> "Loading " <> _progress_module p <> " (" <> T.pack (show (_progress_index p)) <> "/" <> T.pack (show (_progress_total p)) <> ")"
      Activity_Evaluating c -> "Running " <> T.decodeUtf8With lenientDecode (displayCommand c)
      Activity_Idle -> "Ready"
      Activity_Exited c -> "Exited: " <> T.pack (show c)
    summary ds =
      let all' = concat $ Map.elems ds
          errors = length $ filter isError all'
      in T.pack (show errors) <> " errors, " <> T.pack (show (length all' - errors)) <> " warnings"
    showDiagnostics = T.unlines . map showDiagnostic . concat . Map.elems
    showDiagnostic d = T.unlines $
      ( T.pack (diagnosticFile d)
          <> maybe "" (\s -> ":" <> T.pack (show (_position_line (_span_start s))) <> ":" <> T.pack (show (_position_column (_span_start s)))) (_diagnostic_span d)
          <> ": " <> (if isError d then "error" else "warning")
      ) : _diagnostic_message d
