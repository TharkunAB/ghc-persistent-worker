module Main (main) where

import CliWorker.Shim (runShim)

-- | Run the @ghc-shim@ CLI front-end.
main :: IO ()
main = runShim
