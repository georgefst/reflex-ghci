{-|
 - Module: Reflex.Process.GHCi
 - Description: Run GHCi processes in a reflex application
-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Reflex.Process.GHCi
  ( -- * Running GHCi
    GHCi(..)
  , ghci
  , ghciWatch
  , ghciWatchIgnoring
    -- * Cleaning up
  , ProcessGroups
  , withProcessGroups
    -- * Session state
  , Activity(..)
  , Progress(..)
  , LoadResult(..)
  , Evaluated(..)
  , Diagnostics
  , isLoadCommand
  , ghciInput
  , ghciInputSource
    -- * Re-exports
  , module X
  ) where

import Reflex
import Reflex.FSNotify (watchDirectoryTree)
import Reflex.Process (Process(..))

import Control.Concurrent (myThreadId, throwTo)
import Control.Exception (IOException, finally, handle)
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Foldable (for_, toList, traverse_)
import Data.IORef
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.These (These(..))
import System.Directory (getCurrentDirectory)
import System.Exit (ExitCode(..))
import qualified System.FSNotify as FS
import System.FilePath.Posix (takeExtension)
import qualified System.Info as Sys
import qualified System.Posix.Signals as Signals
import qualified System.Process as P

import Reflex.Process.GHCi.Diagnostic as X
import Reflex.Process.Repl as X

-- | A running GHCi session.
data GHCi t = GHCi
  { _ghci_repl :: Repl t
  -- ^ The underlying repl, for its raw output and so on.
  , _ghci_activity :: Dynamic t Activity
  , _ghci_diagnostics :: Dynamic t Diagnostics
  -- ^ The diagnostics that currently apply, by file (see 'diagnosticFile').
  --
  -- GHCi only reports a module's diagnostics when it compiles it, so a reload
  -- that leaves a module alone also leaves its warnings out. These are
  -- therefore kept per file, and a file's are only replaced once it's
  -- compiled again. Those not about a file on disk, such as errors in an
  -- expression typed at the prompt, last until the next command.
  --
  -- Requires @-fdiagnostics-as-json@ (GHC 9.10 or later), which 'ghci' sets
  -- once GHCi is up. Pass it on GHCi's command line as well to cover the
  -- initial load: otherwise that load's diagnostics are plain text, and only
  -- its errors are reported here, when the setup's own reload retries the
  -- modules that failed.
  , _ghci_loaded :: Event t (NonEmpty LoadResult)
  -- ^ Fires when loads finish: the initial one, and each reload. Several can
  -- finish at once, should their output arrive together, hence a list, oldest
  -- first.
  , _ghci_evaluated :: Event t (NonEmpty Evaluated)
  -- ^ Fires when other commands finish, oldest first, as for '_ghci_loaded'.
  -- Whether one threw an exception isn't reported: GHCi only says so in text
  -- meant for people, which a program could imitate by printing the same
  -- thing. That would need GHCi to report exceptions in a structured form, as
  -- @-fdiagnostics-as-json@ does for compile-time diagnostics.
  , _ghci_sent :: Event t (Map Int Command)
  -- ^ The commands given to 'ghci' to send (for 'ghciWatch', the other
  -- commands given to it), with the indices they got (see 'Repl'), in the same
  -- frame as they're given. Those 'ghci' sends itself, such as for reloads,
  -- aren't included.
  }

-- | A command other than a load, once it's finished.
data Evaluated = Evaluated
  { _evaluated_index :: !Int
  -- ^ See 'Repl'.
  , _evaluated_command :: !Command
  , _evaluated_diagnostics :: ![Diagnostic]
  -- ^ Those it reported, such as errors in the expression itself, by file,
  -- then in the order reported. Those not about a file on disk (see 'isSourceFile') also
  -- go into '_ghci_diagnostics' until the next command, but there, there's no
  -- telling which command they came from.
  }
  deriving (Eq, Show)

-- | What GHCi is doing.
data Activity
  = Activity_Loading !(Maybe Progress)
  -- ^ Starting up, or (re)loading modules.
  | Activity_Evaluating !Command
  -- ^ Running a command other than a load: typically evaluating an expression.
  | Activity_Idle
  -- ^ Waiting for a command.
  | Activity_Exited !ExitCode
  deriving (Eq, Show)

-- | The module being compiled, from GHC's @[n of m] Compiling M@.
data Progress = Progress
  { _progress_index :: !Int
  , _progress_total :: !Int
  , _progress_module :: !Text
  }
  deriving (Eq, Ord, Show)

data LoadResult = LoadResult_Ok | LoadResult_Failed
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

type Diagnostics = Map FilePath [Diagnostic]

-- | Whether a command (re)loads modules, as opposed to evaluating something.
isLoadCommand :: Command -> Bool
isLoadCommand c = case C8.words (displayCommand c) of
  w : _ -> w `elem` [":r", ":reload", ":l", ":load", ":add"]
  [] -> False

-- | One unit of input for GHCi: a single line as it is, or several in a
-- @:{@ … @:}@ block, which GHCi takes as one, layout and all. A line of a
-- block that's just @:}@ would end it early.
ghciInput :: ByteString -> Command
ghciInput s = case C8.lines s of
  [l] -> unsafeCommand l
  ls -> unsafeCommand $ C8.intercalate "\n" $ [":{"] <> ls <> [":}"]

-- | What 'ghciInput' was given, but for a final newline.
ghciInputSource :: Command -> ByteString
ghciInputSource c = fromMaybe s $ C8.stripPrefix ":{\n" s >>= C8.stripSuffix "\n:}"
  where s = displayCommand c

-- | Runs a GHCi process, in a process group of its own, so that interrupting
-- it affects nothing else, and so that everything it starts can be killed
-- together once the program is done (see 'withProcessGroups').
--
-- Reloads are requested rather than sent: one requested while an expression
-- is being evaluated interrupts it first, and one requested during a load
-- waits for it to finish (any number of requests coalesce into one reload).
-- Likewise, shutting down interrupts an expression being evaluated, so that it
-- can clean up before GHCi quits, rather than leaving @:q@ unread behind it.
ghci
  :: forall t m.
     ( MonadFix m
     , MonadHold t m
     , MonadIO (Performable m)
     , MonadIO m
     , PerformEvent t m
     , PostBuild t m
     , TriggerEvent t m
     )
  => ProcessGroups -- ^ Where to record GHCi's process group
  -> P.CreateProcess -- ^ How to run GHCi
  -> Event t [Command] -- ^ Send an expression to evaluate
  -> Event t () -- ^ Reload
  -> Event t () -- ^ Shutdown
  -> m (GHCi t)
ghci groups runGhci expr reload shutdown = do
  rec
    r <- repl runGhci { P.create_group = True } setup (map snd <$> inputs) mkMarker isMarker
    -- Its process group's ID is its process ID
    liftIO $ traverse_ (register groups) =<< P.getPid (_process_handle $ _repl_process r)
    g <- session r $ sentFrom inputs (_repl_sent r)
    let inputs = mergeWith (<>)
          [ from False $ command ":r" <$ reloadNow
          , from False $ command ":q" <$ quitNow
          , from True expr
          ]
        activity = current $ _ghci_activity g
    -- Don't allow reloads too close together. Sometimes a single change that
    -- results in a reload might actually cause multiple reload events (e.g.,
    -- an editor writing a file by deleting and writing it, resulting in two
    -- filesystem events)
    reloadThrottled <- throttle 0.1 reload
    let interrupt = performEvent . fmap (\_ -> liftIO $ P.interruptProcessGroupOf $ _process_handle $ _repl_process r)
          . gate (isEvaluating <$> activity)
    interrupted <- interrupt reloadThrottled
    interruptedToQuit <- interrupt shutdown
    let quitNow = leftmost [interruptedToQuit, gate (not . isEvaluating <$> activity) shutdown]
    reloadDeferred <- holdDyn False $ leftmost
      [ False <$ _ghci_loaded g
      , True <$ gate (isLoading <$> activity) reloadThrottled
      ]
    let reloadNow = leftmost
          [ interrupted
          , () <$ gate (current reloadDeferred) (_ghci_loaded g)
          , gate ((== Activity_Idle) <$> activity) reloadThrottled
          ]
    -- If we can't shut down cleanly within 2 seconds, kill it
    forceShutdown <- delay 2 shutdown
    performEvent_ $ ffor forceShutdown $ \_ -> liftIO $ do
      let h = _process_handle $ _repl_process r
      P.interruptProcessGroupOf h
      P.terminateProcess h
  pure g
  where
    isEvaluating = \case
      Activity_Evaluating _ -> True
      _ -> False
    isLoading = \case
      Activity_Loading _ -> True
      _ -> False
    markerSuffix :: ByteString
    markerSuffix = "_reflex_ghci_prompt>"
    isMarker n l = (C8.pack (show n) <> markerSuffix) == l
    -- Prints the same marker line on both stdout and stderr as an ordinary
    -- interactively-evaluated statement, rather than via GHCi's
    -- @:set prompt-function@ (see 'repl' for why).
    mkMarker n =
      let marker = "\\n" <> C8.pack (show n) <> markerSuffix <> "\\n"
          out h = "System.IO.hPutStr System.IO." <> h <> " \"" <> marker <> "\" >> System.IO.hFlush System.IO." <> h
      in out "stderr" <> " >> " <> out "stdout"
    setup =
      [ ":set prompt \"\""
      , ":set prompt-cont \"\""
      , ":set -fno-break-on-exception"
      , ":set -fno-break-on-error"
      , ":set -v1"
      , ":set -fno-hide-source-paths"
      , ":set -fdiagnostics-as-json"
      , ":set -fdiagnostics-color=never"
      -- Load-time errors may have come before any of the above took effect.
      -- Reloading retries the modules that failed, which reports them again.
      , ":r"
      ]

-- | Interpret a GHCi repl's output.
session
  :: forall t m. (Reflex t, MonadFix m, MonadHold t m)
  => Repl t
  -> Event t (Map Int Command)
  -- ^ What to report as '_ghci_sent'
  -> m (GHCi t)
session r sent = do
  -- The commands sent and not yet finished, by index. Sampled, rather than merged in with the output, as a caller may
  -- send a command in response to what's reported here, such as a load finishing, in the same frame, and that's when
  -- '_repl_sent' fires. Output a command gets can't come in that frame anyway. Index 0, startup, is never here.
  unfinished <- foldDyn ($) Map.empty $ mergeWith (.)
    [ (\ixs cs -> List.foldl' (flip Map.delete) cs ixs) <$> _repl_finished r
    , Map.union <$> _repl_sent r
    ]
  let inputs :: Event t [In]
      inputs = mergeWith (<>)
        [ pure . In_Output <$> _repl_output r
        , pure . In_Finished <$> _repl_finished r
        ]
  (st, outs) <- mapAccum (\s (cs, ins) -> List.foldl' (\(s', os) i -> (os <>) <$> step cs i s') (s, []) ins) state0 $
    attach (current unfinished) inputs
  exited <- holdDyn Nothing $ Just <$> _repl_exited r
  let activity = (\ex running s cs -> case (ex, running) of
        (Just c, _) -> Activity_Exited c
        (Nothing, Nothing) -> Activity_Idle
        (Nothing, Just ix) ->
          let progress = _pending_progress =<< Map.lookup ix (_state_pending s)
          in case Map.lookup ix cs of
               Just c | not (isLoadCommand c) -> Activity_Evaluating c
               Just _ -> Activity_Loading progress
               Nothing
                 | ix == 0 -> Activity_Loading progress
                 | otherwise -> Activity_Idle)
        <$> exited <*> _repl_running r <*> st <*> unfinished
  diagnostics <- holdUniqDyn $ ffor2 st unfinished $ \s cs ->
    List.foldl' (\ds (ix, p) -> commitDiagnostics (Map.lookup ix cs) p ds) (_state_diagnostics s) (Map.toList $ _state_pending s)
  pure $ GHCi
    { _ghci_repl = r
    , _ghci_activity = activity
    , _ghci_diagnostics = diagnostics
    , _ghci_loaded = fmapMaybe (\os -> nonEmpty [l | Out_Loaded l <- os]) outs
    , _ghci_evaluated = fmapMaybe (\os -> nonEmpty [e | Out_Evaluated e <- os]) outs
    , _ghci_sent = sent
    }

-- | Tags commands with whether they're the ones of interest, to be picked out again by 'sentFrom'.
from :: Reflex t => Bool -> Event t [Command] -> Event t [(Bool, Command)]
from b = fmap (map ((,) b))

-- | Of the commands sent in a frame, those tagged as of interest, given the tagged commands they were sent from. As
-- '_repl_sent' numbers commands in the order given, the indices it reports pair up with the tags in order.
sentFrom :: Reflex t => Event t [(Bool, Command)] -> Event t (Map Int Command) -> Event t (Map Int Command)
sentFrom = alignEventWithMaybe $ \case
  These cs m ->
    let m' = Map.fromDistinctAscList [ic | ((True, _), ic) <- zip cs (Map.toAscList m)]
    in if Map.null m' then Nothing else Just m'
  _ -> Nothing

-- * Interpreting output

data In
  = In_Output (NonEmpty Line)
  | In_Finished (NonEmpty Int)

data Out
  = Out_Loaded LoadResult
  | Out_Evaluated Evaluated

data State = State
  { _state_pending :: !(Map Int Pending)
  -- ^ Commands that haven't finished, by index.
  , _state_diagnostics :: !Diagnostics
  -- ^ As of the last command to finish.
  }

-- | What we've learnt so far from an unfinished command's output.
data Pending = Pending
  { _pending_progress :: !(Maybe Progress)
  , _pending_compiled :: !(Set FilePath)
  , _pending_diagnostics :: !(Map FilePath [Diagnostic])
  -- ^ Newest first.
  , _pending_result :: !(Maybe LoadResult)
  }

state0 :: State
state0 = State (Map.singleton 0 pending) Map.empty

pending :: Pending
pending = Pending Nothing Set.empty Map.empty Nothing

-- | Take account of some input, given the commands sent and not yet finished. A command with none is a load:
-- startup's, or one whose output (from something the previous command left running) came before it was sent.
step :: Map Int Command -> In -> State -> (State, [Out])
step cs i s = case i of
  In_Output ls ->
    ( s { _state_pending = List.foldl' (\ps l -> Map.alter (Just . line l . fromMaybe pending) (_line_command l) ps) (_state_pending s) (toList ls) }
    , []
    )
  In_Finished ixs -> List.foldl' finish (s, []) ixs
  where
    -- One that printed nothing, such as an import, has nothing pending
    finish (s', os) ix =
      let (p, ps) = first (fromMaybe pending) $ Map.updateLookupWithKey (\_ _ -> Nothing) ix (_state_pending s')
      in ( State ps (commitDiagnostics (Map.lookup ix cs) p (_state_diagnostics s'))
         , os <> [outcome ix p]
         )
    outcome ix p = case Map.lookup ix cs of
      Just c | not (isLoadCommand c) -> Out_Evaluated . Evaluated ix c $ foldMap reverse (_pending_diagnostics p)
      _ -> Out_Loaded $ fromMaybe
        (if any (any isError) (_pending_diagnostics p) then LoadResult_Failed else LoadResult_Ok)
        (_pending_result p)

-- | Take account of a line of a command's output.
line :: Line -> Pending -> Pending
line (Line _ s l) p = case s of
  Stream_Stdout
    | Just (prog, file) <- compiling l -> p
        { _pending_progress = Just prog
        , _pending_compiled = Set.insert file $ _pending_compiled p
        }
    | "Ok," `C8.isPrefixOf` l -> p { _pending_result = Just LoadResult_Ok }
    | "Failed," `C8.isPrefixOf` l -> p { _pending_result = Just LoadResult_Failed }
    | otherwise -> p
  Stream_Stderr
    | Just d <- parseDiagnostic l -> p
        { _pending_diagnostics = Map.insertWith (<>) (diagnosticFile d) [d] $ _pending_diagnostics p }
    | otherwise -> p

-- | Apply a command's diagnostics to those from before it: the files it
-- compiled get its diagnostics in place of their old ones, and those not
-- about a file on disk are replaced outright. A @:load@ replaces the set of
-- modules altogether, and with it every old diagnostic.
--
-- This assumes that the path in GHC's @[n of m] Compiling@ line is spelt the
-- same as the diagnostics' @span.file@: otherwise a file's old diagnostics
-- would never be replaced. So far, they've matched whether absolute (as under
-- @cabal repl@) or relative.
commitDiagnostics :: Maybe Command -> Pending -> Diagnostics -> Diagnostics
commitDiagnostics c p old = Map.union (reverse <$> _pending_diagnostics p) $
  if replacesModules
    then Map.empty
    else Map.filterWithKey (\f _ -> isSourceFile f && not (Set.member f $ _pending_compiled p)) old
  where
    replacesModules = case C8.words . displayCommand <$> c of
      Just (w : _) -> w `elem` [":l", ":load"]
      _ -> False

-- | Parse GHC's progress output:
--
-- > [ 3 of 13] Compiling Common.Api       ( /path/to/Common/Api.hs, interpreted )[common-0.1.0.0-inplace]
compiling :: ByteString -> Maybe (Progress, FilePath)
compiling l = do
  r0 <- C8.stripPrefix "[" l
  (n, r1) <- C8.readInt $ C8.dropWhile (== ' ') r0
  r2 <- C8.stripPrefix " of " r1
  (total, r3) <- C8.readInt r2
  r4 <- C8.stripPrefix "] Compiling " r3
  let (modName, r5) = C8.break (== ' ') r4
      file = C8.takeWhile (/= ',') $ C8.dropWhile (== ' ') $ C8.drop 1 $ C8.dropWhile (/= '(') r5
  pure (Progress n total (decode modName), C8.unpack file)

decode :: ByteString -> Text
decode = decodeUtf8With lenientDecode

-- * Cleaning up

-- | Where GHCi sessions' process groups are recorded, so that they can be
-- killed once the program is done with them: see 'withProcessGroups'.
newtype ProcessGroups = ProcessGroups { register :: P.Pid -> IO () }

-- | Run something that uses 'ghci', making sure that however it ends, no
-- process a GHCi session started outlives it. Shutting a session down sends
-- @:q@, and terminates GHCi should it not quit in time, but that can leave
-- survivors: whatever an expression started, say. And a program that ends
-- without shutting its sessions down leaves GHCi itself running, should it be
-- busy evaluating an expression, rather than reading the input that has gone
-- away. Usually the groups have already gone by the end, hence ignoring
-- 'IOException', as there is then nothing to signal.
--
-- Closing the terminal (SIGHUP) or being asked to stop (SIGTERM) would
-- otherwise end the program without any cleanup, so those become an exception
-- in the calling thread, which should therefore be the main one. Something
-- run within may replace these handlers with its own, as reflex-vty does, as
-- long as it then returns normally.
withProcessGroups :: (ProcessGroups -> IO a) -> IO a
withProcessGroups act = do
  groups <- newIORef []
  caller <- myThreadId
  for_ [Signals.sigHUP, Signals.sigTERM] $ \s ->
    Signals.installHandler s (Signals.CatchOnce $ throwTo caller $ ExitFailure 1) Nothing
  act (ProcessGroups $ \g -> atomicModifyIORef' groups $ \gs -> (g : gs, ()))
    `finally` (traverse_ (handle (\(_ :: IOException) -> pure ()) . Signals.signalProcessGroup Signals.sigKILL) =<< readIORef groups)

-- | Run a GHCi process that watches for changes to Haskell source files in the
-- current directory and reloads if they are modified
ghciWatch
  :: ( TriggerEvent t m
     , PerformEvent t m
     , MonadIO (Performable m)
     , PostBuild t m
     , MonadIO m
     , MonadFix m
     , MonadHold t m
     )
  => ProcessGroups
  -> P.CreateProcess
  -> Behavior t (Maybe Command)
  -- ^ Expression to evaluate after each successful load, as of that load
  -> Event t [Command]
  -- ^ Other commands to send, such as expressions typed in by a user
  -> Event t ()
  -> Event t ()
  -> m (GHCi t)
ghciWatch = ghciWatchIgnoring (const $ const False)

ghciWatchIgnoring
  :: ( TriggerEvent t m
     , PerformEvent t m
     , MonadIO (Performable m)
     , PostBuild t m
     , MonadIO m
     , MonadFix m
     , MonadHold t m
     )
  => (FilePath -> FilePath -> Bool)
  -- ^ Given the directory being watched and a changed file's path, whether to ignore the change
  -> ProcessGroups
  -> P.CreateProcess
  -> Behavior t (Maybe Command)
  -- ^ Expression to evaluate after each successful load, as of that load
  -> Event t [Command]
  -- ^ Other commands to send, such as expressions typed in by a user
  -> Event t ()
  -> Event t ()
  -> m (GHCi t)
ghciWatchIgnoring ignore groups p mexpr other reload shutdown = do
  -- Get the current directory so we can observe changes in it
  dir <- liftIO getCurrentDirectory

  -- TODO: Separate the filesystem event logic into its own function
  -- Watch the project directory for changes
  pb <- getPostBuild
  -- TODO Handle changes to "src" and ".cabal" differently. ":r" is only really appropriate
  -- when there are changes to loaded modules.
  -- We could use ":show modules" to see which hs files are loaded and determine what to do based
  -- on that, but we'll need to parse that output.

  -- On macOS, use the polling backend due to https://github.com/luite/hfsevents/issues/13
  -- TODO check if this is an issue with nixpkgs
  let fsConfig = FS.defaultConfig
        { FS.confWatchMode =
            if Sys.os == "darwin"
              then FS.WatchModePoll 200000
              else FS.WatchModeOS
        }
  fsEvents <- watchDirectoryTree fsConfig (dir <$ pb) $ \e ->
    takeExtension (FS.eventPath e) `elem` [".hs", ".lhs"]
      && not (ignore dir (FS.eventPath e))

  -- Events are batched because otherwise we'd get several updates corresponding to one
  -- user-level change. For example, saving a file in vim results in an event claiming
  -- the file was removed followed almost immediately by an event adding the file
  batchedFsEvents <- batchOccurrences 0.05 fsEvents

  -- Call GHCi, request a reload every time the files we're watching change.
  let reloadEvents = (() <$ batchedFsEvents) <> reload

  rec g <- ghci groups p (map snd <$> inputs) reloadEvents shutdown
      -- Only the latest load decides whether the app should start. Sent as
      -- soon as the load finishes: an earlier version waited 0.1 s first, for
      -- reasons never recorded, so a suspect should something odd turn up.
      let sendExpr = attachWithMaybe (\e ls -> case NE.last ls of
            LoadResult_Ok -> pure <$> e
            LoadResult_Failed -> Nothing) mexpr (_ghci_loaded g)
          inputs = mergeWith (<>) [from False sendExpr, from True other]
  pure g {_ghci_sent = sentFrom inputs $ _ghci_sent g}
