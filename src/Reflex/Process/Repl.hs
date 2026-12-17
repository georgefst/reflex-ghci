{-|
 - Module: Reflex.Process.Repl
 - Description: Run repl-like processes in a reflex application.
-}

{-# Language BangPatterns #-}
{-# Language FlexibleContexts #-}
{-# Language LambdaCase #-}
{-# Language OverloadedStrings #-}
{-# Language RecursiveDo #-}
{-# Language ScopedTypeVariables #-}
module Reflex.Process.Repl
  ( -- * Running a repl
    Repl(..)
  , repl
    -- * Output
  , Stream(..)
  , Line(..)
    -- ** Splitting output into lines
  , StreamState(..)
  , streamState0
  , stepStream
    -- * Commands
  , Command
  , unsafeCommand
  , command
  , commands
  , displayCommand
  ) where

import Control.Concurrent (forkIO)
import Control.Monad
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Align (align)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.Map as Map
import Data.Map (Map)
import Data.These (These(..))
import Reflex
import Reflex.Process
import System.Exit (ExitCode)
import qualified System.Process as P

-- * REPL

-- | A running 'repl' session.
--
-- Every command sent to the repl gets an index, counting up from 1. Index 0 is
-- reserved for the session's startup: everything the process prints before it
-- reads its first command, plus the output of the setup lines given to 'repl'.
--
-- Nothing here accumulates output: each line is reported once, as it arrives,
-- and it's up to the consumer to keep whatever it needs. A session that runs
-- for days, or a command that never finishes (a server, say), therefore costs
-- nothing beyond what its consumers choose to retain.
data Repl t = Repl
  { _repl_process :: Process t ByteString ByteString
  -- ^ The underlying repl process: its handle, its raw output, and so on.
  , _repl_sent :: Event t (Map Int Command)
  -- ^ Commands as they are written to the repl's stdin, keyed by index. Fires
  -- in the same frame as they're given to 'repl', numbered in the order given,
  -- so that a caller can tell which index each of its commands got.
  , _repl_output :: Event t (NonEmpty Line)
  -- ^ Complete lines of output, in the order they were read, each tagged with
  -- the index of the command that produced it. The markers that delimit
  -- commands are not included. Should the process exit after an unterminated
  -- line (or a blank one held back, as it may precede a marker), that line
  -- isn't reported.
  , _repl_finished :: Event t (NonEmpty Int)
  -- ^ Indices, in ascending order, of commands whose output is now complete:
  -- every line they will ever produce, on both streams, has been reported.
  , _repl_running :: Dynamic t (Maybe Int)
  -- ^ The index whose output is being awaited, or 'Nothing' when every command
  -- sent has finished.
  , _repl_exited :: Event t ExitCode
  -- ^ Fires when the repl process exits.
  }

-- | One of the repl's output streams.
data Stream = Stream_Stdout | Stream_Stderr
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | A complete line of output, without its newline.
data Line = Line
  { _line_command :: !Int
  -- ^ Index of the command that produced this line (see 'Repl').
  , _line_stream :: !Stream
  , _line_text :: !ByteString
  }
  deriving (Eq, Ord, Show, Read)

-- | Run a repl and feed it commands, reporting its output line by line,
-- attributed to the command that produced it.
--
-- Commands are told apart by markers: after each command, a statement is
-- submitted that prints a marker line to /both/ stdout and stderr. Once both
-- streams have reached the marker that follows a command, that command's
-- output is complete. The repl in question must therefore be able to print
-- the same line on both streams on request.
repl
  :: forall t m.
     ( MonadFix m
     , MonadHold t m
     , MonadIO (Performable m)
     , MonadIO m
     , PerformEvent t m
     , PostBuild t m
     , TriggerEvent t m
     )
  => P.CreateProcess
  -- ^ Command to run to enter repl
  -> [ByteString]
  -- ^ Lines to send before any command, as part of startup (index 0): typically
  -- configuration for the repl itself.
  -> Event t [Command]
  -- ^ Commands to send to the repl
  -> (Int -> ByteString)
  -- ^ Given an index @n@, a repl statement which prints the same marker line
  -- to /both/ stdout and stderr, satisfying @isMarker n@. It is submitted
  -- immediately after command @n - 1@ (or after the setup lines, for @n = 1@),
  -- and announces that the output of every index below @n@ is complete. The
  -- printed text may begin with a newline, to put the marker on a line of its
  -- own even if the previous output didn't end in one: a blank line
  -- immediately before a marker is dropped.
  --
  -- A marker has to be an ordinary evaluated statement rather than, for GHCi,
  -- its own prompt, for two independent reasons:
  --
  --   * @:set prompt-function@ is rejected outright under
  --     @-fexternal-interpreter@ ("this operation requires
  --     -fno-external-interpreter"), and GHCi turns that on unconditionally
  --     when cross-compiling -- as it does for wasm32-wasi.
  --
  --   * @:set prompt@ would survive that, but GHCi writes no prompt at all when
  --     its stdin is not a terminal, which is exactly how it is driven here.
  -> (Int -> ByteString -> Bool)
  -- ^ @isMarker n line@: whether @line@ is the marker printed by @mkMarker n@.
  -> m (Repl t)
repl runRepl setup cmds mkMarker isMarker = do
  sent <- fmap (ffilter (not . Map.null)) $
    mapAccum_ (\n cs -> (n + length cs, Map.fromList (zip [n ..] cs))) 1 cmds
  pb <- getPostBuild
  let setupMessage = C8.concat (map (<> "\n") setup) <> mkMarker 1 <> "\n"
      commandsMessage m = C8.concat
        [ unCommand c <> "\n" <> mkMarker (ix + 1) <> "\n" | (ix, c) <- Map.toAscList m ]
  proc <- createProcess runRepl $ ProcessConfig
    { _processConfig_stdin = SendPipe_Message <$> mergeWith (<>)
        [ setupMessage <$ pb
        , commandsMessage <$> ffilter (not . Map.null) sent
        ]
    , _processConfig_signal = never
    }
  exited <- performEventAsync $ ffor pb $ \_ cb ->
    liftIO $ void $ forkIO $ cb <=< P.waitForProcess $ _process_handle proc
  (streams, output) <- mapAccum (\ss new -> stepStreams isMarker new ss) (streamState0, streamState0) $
    align (_process_stdout proc) (_process_stderr proc)
  -- Both streams have to pass a command's closing marker before it's done.
  done <- holdUniqDyn $ ffor streams $ \(o, e) -> min (_streamState_current o) (_streamState_current e)
  lastSent <- holdDyn 0 $ fst . Map.findMax <$> ffilter (not . Map.null) sent
  pure $ Repl
    { _repl_process = proc
    , _repl_sent = sent
    , _repl_output = fmapMaybe nonEmpty output
    , _repl_finished = attachWithMaybe (\old new -> nonEmpty [old .. new - 1]) (current done) (updated done)
    , _repl_running = zipDynWith (\d s -> if d <= s then Just d else Nothing) done lastSent
    , _repl_exited = exited
    }

-- * Output lines

-- | The state of splitting one output stream into lines.
data StreamState = StreamState
  { _streamState_current :: !Int
  -- ^ The index this stream's output is currently attributed to.
  , _streamState_partial :: ![ByteString]
  -- ^ The incomplete line at the end of the output so far, in pieces, newest
  -- first. Kept in pieces so that a long line arriving in many chunks is only
  -- copied once, when it's complete.
  , _streamState_blank :: !Bool
  -- ^ Whether a blank line is being held back, because it may be the one that
  -- precedes a marker.
  }
  deriving (Eq, Show)

streamState0 :: StreamState
streamState0 = StreamState 0 [] False

-- | Feed a chunk of output to a stream, returning the complete lines it
-- finishes, each tagged with its command's index.
stepStream :: (Int -> ByteString -> Bool) -> ByteString -> StreamState -> (StreamState, [(Int, ByteString)])
stepStream isMarker chunk st = case C8.elemIndexEnd '\n' chunk of
  Nothing -> (st { _streamState_partial = chunk : _streamState_partial st }, [])
  Just i ->
    let (complete, rest) = C8.splitAt (i + 1) chunk
        ls = C8.lines $ C8.concat $ reverse $ complete : _streamState_partial st
        (cur, blank, out) = List.foldl' step (_streamState_current st, _streamState_blank st, id) ls
    in ( StreamState cur [rest | not (C8.null rest)] blank
       , out []
       )
  where
    step (!cur, blank, out) l
      | isMarker (cur + 1) l = (cur + 1, False, out)
      | otherwise =
          let out' = if blank then out . ((cur, "") :) else out
          in if C8.null l
               then (cur, True, out')
               else (cur, False, out' . ((cur, l) :))

stepStreams
  :: (Int -> ByteString -> Bool)
  -> These ByteString ByteString
  -> (StreamState, StreamState)
  -> ((StreamState, StreamState), [Line])
stepStreams isMarker new (o, e) = case new of
  This a -> let (o', ls) = go Stream_Stdout a o in ((o', e), ls)
  That b -> let (e', ls) = go Stream_Stderr b e in ((o, e'), ls)
  These a b ->
    let (o', ls) = go Stream_Stdout a o
        (e', ls') = go Stream_Stderr b e
    in ((o', e'), ls <> ls')
  where
    go s chunk st =
      let (st', ls) = stepStream isMarker chunk st
      in (st', [Line ix s l | (ix, l) <- ls])

-- * Commands to send to the repl

-- | A string that will be sent to the repl for evaluation. A newline will be
-- appended to the end of the string. 'Command's should not themselves contain
-- newlines, unless the repl takes them all as one input, as GHCi does a
-- @:{@ … @:}@ block (see 'Reflex.Process.GHCi.ghciInput').
newtype Command = Command { unCommand :: ByteString }
  deriving (Show, Read, Eq, Ord)

-- | Constructs a 'Command' without checking for newlines. If there are
-- newlines in the input, things will not work properly.
unsafeCommand :: ByteString -> Command
unsafeCommand = Command

-- | Convert a 'ByteString' into a set of 'Command's. Any newlines found in the
-- input are considered 'Command' separators.
command :: ByteString -> [Command]
command = map Command . filter (not . C8.null) . C8.splitWith (=='\n')

-- | Convert a 'ByteString' into a set of 'Command's. Any newlines found in the
-- input are considered 'Command' separators.
commands :: [ByteString] -> [Command]
commands = map Command . filter (not . C8.null) . concatMap (C8.splitWith (=='\n'))

-- | Turn a command back into a 'ByteString'.
displayCommand :: Command -> ByteString
displayCommand = unCommand
