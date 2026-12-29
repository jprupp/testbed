-- | The tests, or a test run in miniature that a test kills.
module Main (main) where

import Discovered qualified
import System.Environment (getArgs)
import Test.Hspec (hspec)
import Victim (victim)

main :: IO ()
main =
  getArgs >>= \case
    "victim" : arguments -> victim arguments
    _ -> hspec Discovered.spec
