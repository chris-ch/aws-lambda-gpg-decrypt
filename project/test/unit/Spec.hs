module Main (main) where

import Test.Hspec (hspec)

import qualified DecryptionSpec
import qualified EndpointSpec
import qualified MessagesSpec
import qualified S3UriSpec

-- | Unit tests: no AWS access needed. Run from the package directory (cabal does that).
main :: IO ()
main = hspec $ do
  S3UriSpec.spec
  EndpointSpec.spec
  MessagesSpec.spec
  DecryptionSpec.spec
