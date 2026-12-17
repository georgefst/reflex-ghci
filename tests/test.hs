{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}

import Control.Monad
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Foldable (toList)
import qualified Data.List as List
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Text as T
import Reflex
import Reflex.Host.Headless (runHeadlessApp)
import System.Directory (copyFile, getCurrentDirectory, withCurrentDirectory)
import System.Exit (exitFailure)
import System.IO.Temp (withSystemTempDirectory)
import qualified System.Process as P

import Reflex.Process.GHCi

ghciExe :: FilePath
ghciExe = "ghci"

main :: IO ()
main = do
  results <- sequence [lineSplittingTest, ghciTest, batchTest, watchAndReloadTest]
  unless (and results) exitFailure

-- | Commands sent together, which can then finish together: each is still reported.
batchTest :: IO Bool
batchTest = do
  putStrLn "batchTest:"
  withProcessGroups $ \groups -> runHeadlessApp $ do
    pb <- getPostBuild
    g <- ghci groups (P.shell ghciExe) (commands ["1", "2", "3", ":q"] <$ pb) never never
    evaluated <- foldDyn (flip (<>) . toList) [] $ _ghci_evaluated g
    sent <- foldDyn (flip Map.union) Map.empty $ _ghci_sent g
    performEvent $ ffor (tag ((,) <$> current evaluated <*> current sent) (_repl_exited $ _ghci_repl g)) $ \(es, s) -> liftIO $
      and <$> sequence
        [ check "Every evaluation reported" (map (displayCommand . _evaluated_command) es) ["1", "2", "3"]
        , check "Indices of the commands given together" (displayCommand <$> s) (Map.fromList $ zip [1 ..] ["1", "2", "3", ":q"])
        ]

-- | Output by command index: (stdout, stderr)
type Output = Map Int ([ByteString], [ByteString])

collectOutput :: (Reflex t, MonadHold t m, MonadFix m) => Repl t -> m (Dynamic t Output)
collectOutput r = foldDyn (\ls m -> List.foldl' add m (toList ls)) Map.empty (_repl_output r)
  where
    add m (Line ix s l) = Map.insertWith (\(o, e) (o', e') -> (o' <> o, e' <> e)) ix (case s of
      Stream_Stdout -> ([l], [])
      Stream_Stderr -> ([], [l])) m

lineSplittingTest :: IO Bool
lineSplittingTest = do
  putStrLn "lineSplittingTest:"
  let isMarker n l = l == C8.pack (show n) <> ">"
      feed = List.foldl' (\(st, out) c -> (out <>) <$> stepStream isMarker c st) (streamState0, [])
  and <$> sequence
    [ check "lines split across chunks" (snd $ feed ["ab", "c\nd", "e\n"]) [(0, "abc"), (0, "de")]
    , check "marker on its own line, after a newline" (snd $ feed ["a\n", "\n1>\n", "b\n"]) [(0, "a"), (1, "b")]
    , check "marker after unterminated output" (snd $ feed ["a", "\n1>\n"]) [(0, "a")]
    , check "genuine trailing blank line kept" (snd $ feed ["a\n\n", "\n1>\n"]) [(0, "a"), (0, "")]
    , check "marker split across chunks" (snd $ feed ["a\n\n1", ">\nb\n"]) [(0, "a"), (1, "b")]
    , check "only the next marker counts" (snd $ feed ["2>\n1>\n2>\n"]) [(0, "2>")]
    ]

ghciTest :: IO Bool
ghciTest = do
  putStrLn "ghciTest:"
  withProcessGroups $ \groups -> runHeadlessApp $ do
    rec
      g <- ghci groups (P.shell ghciExe) cmds never never
      let r = _ghci_repl g
          -- Each command is sent once the previous one has finished, so that
          -- the diagnostics as of each can be checked: '_ghci_diagnostics'
          -- only gives them as of the end of a frame, in which several
          -- commands could otherwise finish.
          cmds = fforMaybe (_repl_finished r) $ \ixs -> pure <$> Map.lookup (last (toList ixs) + 1) script
          script = Map.fromList $ zip [1 :: Int ..] $ commands
            [ ":l tests/exe-pkg/Main.hs" -- 1
            , "main" -- 2
            , ":l tests/lib-pkg-err/src/MyLib/One.hs tests/lib-pkg-err/src/MyLib/Two.hs tests/lib-pkg-err/src/MyLib/Three.hs tests/lib-pkg-err/src/MyLib.hs" -- 3
            , ":l tests/lib-pkg/src/MyLib/One.hs tests/lib-pkg/src/MyLib/Two.hs tests/lib-pkg/src/MyLib/Three.hs tests/lib-pkg/src/MyLib.hs" -- 4
            , "import MyLib" -- 5
            , "err" -- 6
            , "notFound" -- 7
            , "done" -- 8
            , "putStr \"a\\n\\n\"" -- 9
            , "putStr \"b\"" -- 10
            ]
            <> [ghciInput multiLine] -- 11
            <> commands [":q"] -- 12
          -- Not the same at all on one line
          multiLine = "do\n  putStrLn \"x\"\n  putStrLn \"y\""
    output <- collectOutput r
    loads <- foldDyn (flip (<>) . toList) [] $ _ghci_loaded g
    evaluated <- foldDyn (flip (<>) . toList) [] $ _ghci_evaluated g
    sent <- foldDyn (flip Map.union) Map.empty $ _ghci_sent g
    -- Diagnostics as of the end of each command
    diagnostics <- foldDyn (uncurry Map.insert) Map.empty $
      attachPromptlyDynWith (\ds ixs -> (last (toList ixs), ds)) (_ghci_diagnostics g) (_repl_finished r)
    passed <- performEvent $ ffor (tag ((,,,,) <$> current output <*> current loads <*> current evaluated <*> current diagnostics <*> current sent) (_repl_exited r)) $ \(o, ls, es, ds, s) -> liftIO $ do
      let out ix = maybe [] fst $ Map.lookup ix o
          errorsAt ix = [d | d <- maybe [] (concat . Map.elems) (Map.lookup ix ds), isError d]
      and <$> sequence
        [ check "Load and run (exe-pkg/Main.hs:main)" (out 2) ["Hello, Haskell!"]
        , check "Loads: startup, exe-pkg, lib-pkg-err, lib-pkg" ls [LoadResult_Ok, LoadResult_Ok, LoadResult_Failed, LoadResult_Ok]
        , check "Evaluations" (map (ghciInputSource . _evaluated_command) es) ["main", "import MyLib", "err", "notFound", "done", "putStr \"a\\n\\n\"", "putStr \"b\"", multiLine]
        , check "Evaluations' indices" (map _evaluated_index es) [2, 5, 6, 7, 8, 9, 10, 11]
        , check "Indices of the commands given" s script
        , check "Evaluation's own error (notFound)" (map (any (T.isInfixOf "Variable not in scope: notFound") . _diagnostic_message) . concatMap _evaluated_diagnostics $ filter ((== 7) . _evaluated_index) es) [True]
        , check "No error of its own (done)" (concatMap _evaluated_diagnostics $ filter ((== 8) . _evaluated_index) es) []
        , check "Failed load reports a structured error" (any (T.isInfixOf "Multiple declarations") $ concatMap _diagnostic_message $ errorsAt 3) True
        , check "Successful load clears it" (errorsAt 4) []
        , check "Load summary (lib-pkg)" (any ("Ok, four modules loaded" `C8.isInfixOf`) (out 4)) True
        , check "Variable not in scope (notFound)" (any (T.isInfixOf "Variable not in scope: notFound") $ concatMap _diagnostic_message $ errorsAt 7) True
        , check "Interactive error gone after the next command" (errorsAt 8) []
        , check "Expression completed (done)" (out 8) ["done"]
        , check "Trailing blank line kept" (out 9) ["a", ""]
        , check "Unterminated output" (out 10) ["b"]
        , check "Multi-line input, layout and all" (out 11) ["x", "y"]
        , check "Quit" (out 12) ["Leaving GHCi."]
        ]
    pure $ passed

watchAndReloadTest :: IO Bool
watchAndReloadTest = withSystemTempDirectory "reflex-ghci-test" $ \p -> do
  putStrLn "watchAndReloadTest:"
  src <- getCurrentDirectory
  P.callProcess "cp" ["-r", src <> "/tests/lib-pkg-err", p]
  let cmd = P.proc ghciExe ["-fdiagnostics-as-json", "-i" <> p <> "/lib-pkg-err/src", "MyLib"]
  withCurrentDirectory p $ withProcessGroups $ \groups -> runHeadlessApp $ do
    -- Quits once the fixed file has loaded
    rec g <- ghciWatch groups cmd (pure Nothing) never never $ () <$ ffilter (elem LoadResult_Ok) (_ghci_loaded g)
    loadFailedDelayed <- debounce 0.5 $ ffilter (elem LoadResult_Failed) $ _ghci_loaded g
    performEvent_ $ ffor loadFailedDelayed $ \_ -> liftIO $ do
      putStrLn "copying fixed file"
      copyFile (src <> "/tests/lib-pkg/src/MyLib/Three.hs")
               (p <> "/lib-pkg-err/src/MyLib/Three.hs")
    -- The latest of the loads that finish together, which the diagnostics are as of
    let loaded = NE.last <$> _ghci_loaded g
    loads <- foldDyn (:) [] loaded
    diagnosticsAfterLoads <- foldDyn (:) [] $ tag (current $ _ghci_diagnostics g) loaded
    performEvent $ ffor (tag ((,) <$> current loads <*> current diagnosticsAfterLoads) (_repl_exited $ _ghci_repl g)) $ \(ls, ds) -> liftIO $
      and <$> sequence
        [ check "Failed to load, then loaded once fixed" (List.nub $ reverse ls) [LoadResult_Failed, LoadResult_Ok]
        , check "Errors reported, then cleared" (map (any (any isError)) $ reverse ds) (map (== LoadResult_Failed) $ reverse ls)
        ]

check :: (Eq a, Show a) => String -> a -> a -> IO Bool
check name actual expected
  | actual == expected = True <$ putStrLn ("PASSED: " <> name)
  | otherwise = False <$ putStrLn ("FAILED: " <> name <> "\n  expected: " <> show expected <> "\n  actual:   " <> show actual)
