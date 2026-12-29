-- | The design of the clean-up, as a pure machine: one program, its child, and
-- everyone who may signal them. The test goes through every order of events.
module Testbed.HelperModelSpec (spec) where

import Data.Set (Set)
import Data.Set qualified as Set
import Test.Hspec

-- | What one thread does, a step at a time
data Step
  = -- | start the process, which waits at the gate
    Fork
  | -- | tell the helper of the process
    TellGroup
  | -- | start the thread that waits for the end of the process
    Watch
  | -- | let the program run, or end it if the workspace is over
    OpenGate
  | -- | wait until the process has ended
    AwaitEnd
  | TakeLock
  | DropLock
  | KillGroup
  | -- | tell the helper to forget the process, or wait for its end if the
    -- workspace is over
    TellEnded
  | -- | reap the process, which gives its number away
    Reap
  | -- | signal the process, unless it is known to be over
    Signal
  | ClosePipe
  deriving (Eq, Ord, Show)

data Program
  = Unborn
  | Gated
  | Alive
  | Zombie
  | -- | its number belongs to a process of somebody else
    Stranger
  deriving (Eq, Ord, Show)

data Cleaner = Reading | Killing | Ended
  deriving (Eq, Ord, Show)

data State = State
  { program :: Program,
    -- | a child of the program, in its group
    child :: Bool,
    -- | the tests are alive, and with them all their threads
    tests :: Bool,
    pipeOpen :: Bool,
    -- | what is in the pipe: whether the group is there
    pipe :: [Bool],
    helper :: Cleaner,
    -- | the helper knows of the group
    known :: Bool,
    -- | the last word of the launcher reached the helper
    told :: Bool,
    locked :: Bool,
    launcher, watcher, user, closer :: [Step],
    watched :: Bool,
    -- | somebody signalled a stranger
    wrong :: Bool
  }
  deriving (Eq, Ord, Show)

data Design = Design {launching, watching :: [Step]}

design :: Design
design =
  Design
    { launching = [Fork, TellGroup, Watch, OpenGate],
      watching = [AwaitEnd, TakeLock, KillGroup, TellEnded, Reap, DropLock]
    }

begin :: Design -> State
begin d =
  State
    { program = Unborn,
      child = False,
      tests = True,
      pipeOpen = True,
      pipe = [],
      helper = Reading,
      known = False,
      told = False,
      locked = False,
      launcher = d.launching,
      watcher = d.watching,
      user = [TakeLock, Signal, DropLock],
      closer = [ClosePipe],
      watched = False,
      wrong = False
    }

-- | Every state that may come next
next :: State -> [State]
next s = byThreads <> byProgram <> byHelper <> byDeath
  where
    byThreads
      | s.tests =
          concat
            [ advance s.launcher (\rest t -> t {launcher = rest}),
              advance s.watcher (\rest t -> t {watcher = rest}),
              advance s.user (\rest t -> t {user = rest}),
              advance s.closer (\rest t -> t {closer = rest})
            ]
      | otherwise = []
    advance [] _ = []
    advance (step : rest) put = map (put rest) (perform step s)
    byProgram = case s.program of
      Alive -> [s {program = Zombie}, s {child = True}]
      -- the kernel closed the gate, so there is nothing to read
      Gated | not s.tests -> [s {program = Zombie}]
      -- "Testbed.Internal.Helper" says why its number is not given away here
      _ -> []
    byHelper = case s.helper of
      Reading
        | message : rest <- s.pipe -> [s {pipe = rest, known = message}]
        | not s.pipeOpen -> [s {helper = Killing}]
        | otherwise -> []
      Killing -> [(if s.known then killGroup s else s) {helper = Ended}]
      Ended -> []
    byDeath = [s {tests = False, pipeOpen = False} | s.tests]

perform :: Step -> State -> [State]
perform step s = case step of
  Fork -> [s {program = Gated}]
  TellGroup
    | s.pipeOpen -> [s {pipe = s.pipe <> [True], told = True}]
    | otherwise -> [s]
  Watch -> [s {watched = True}]
  OpenGate -> case s.program of
    Gated -> [s {program = if s.told then Alive else Zombie}]
    _ -> [s]
  AwaitEnd -> [s | s.watched, s.program == Zombie]
  TakeLock -> [s {locked = True} | not s.locked]
  DropLock -> [s {locked = False}]
  KillGroup -> [killGroup s]
  TellEnded
    | s.pipeOpen -> [s {pipe = s.pipe <> [False]}]
    | otherwise -> [s | s.helper == Ended]
  Reap -> [s {program = Stranger}]
  Signal
    -- the lock is free, so the watcher is before all its steps or after them
    | s.program == Unborn || null s.watcher -> [s]
    | otherwise -> [killGroup s]
  ClosePipe -> [s {pipeOpen = False}]

killGroup :: State -> State
killGroup s = case s.program of
  Stranger -> s {wrong = True}
  Unborn -> s
  _ -> s {program = Zombie, child = False}

reachable :: State -> Set State
reachable start = go (Set.singleton start) [start]
  where
    go seen [] = seen
    go seen (s : others) =
      let new = filter (`Set.notMember` seen) (next s)
       in go (foldr Set.insert seen new) (new <> others)

-- | The states that must not be
faults :: Design -> [State]
faults d = filter (\s -> s.wrong || left s) (Set.toList (reachable (begin d)))
  where
    left s = s.helper == Ended && (s.program == Alive || s.child)

-- | Where nothing more can happen, all must be over
stuck :: Design -> [State]
stuck d = [s | s <- Set.toList (reachable (begin d)), null (next s), s.helper /= Ended]

spec :: Spec
spec = describe "the model of the clean-up" $ do
  it "signals no process of somebody else, and leaves no process behind" $
    faults design `shouldBe` []
  it "always comes to its end" $
    stuck design `shouldBe` []
  it "goes through many orders of events" $
    Set.size (reachable (begin design)) `shouldSatisfy` (> 500)
  describe "finds the fault in a design" $ do
    it "whose program runs before the helper knows of it" $
      faults design {launching = [Fork, Watch, OpenGate, TellGroup]} `shouldSatisfy` (not . null)
    it "whose watcher starts before the helper knows of the program" $
      faults design {launching = [Fork, Watch, TellGroup, OpenGate]} `shouldSatisfy` (not . null)
    it "that reaps before it tells the helper" $
      faults design {watching = [AwaitEnd, TakeLock, KillGroup, Reap, TellEnded, DropLock]}
        `shouldSatisfy` (not . null)
    it "that leaves the children of an ended program" $
      faults design {watching = [AwaitEnd, TakeLock, TellEnded, Reap, DropLock]} `shouldSatisfy` (not . null)
