module Main (main) where

import System.Environment (lookupEnv)
import System.Exit (exitSuccess)
import Test.Hspec (hspec)

import qualified AWSSpec

-- | Integration tests against a local AWS emulator such as moto.
-- They create buckets and secrets, so they only run when AWS_ENDPOINT_URL points at
-- an emulator: never against a real AWS account.
main :: IO ()
main = do
  mbEndpoint <- lookupEnv "AWS_ENDPOINT_URL"
  case mbEndpoint of
    Nothing -> do
      putStrLn "Skipping AWS integration tests: AWS_ENDPOINT_URL is not set (point it at an AWS emulator such as moto to run them)."
      exitSuccess
    Just endpoint -> do
      putStrLn $ "Running AWS integration tests against " <> endpoint
      hspec AWSSpec.spec
