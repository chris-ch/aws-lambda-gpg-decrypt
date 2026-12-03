module DecryptionSpec (spec) where

import qualified Data.ByteString as BS
import Data.Either (isLeft)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

import GPGDecryption (decryptGPG)

-- | Throw-away key pair generated for these tests only (see fixtures/README.md).
fixture :: FilePath -> IO BS.ByteString
fixture name = BS.readFile ("test" </> "fixtures" </> name)

spec :: Spec
spec = describe "decryptGPG" $ do
  it "decrypts with the right key and passphrase" $ do
    key <- fixture "test-private-key.asc"
    encrypted <- fixture "encrypted-for-test-key.gpg"
    expected <- fixture "plaintext.txt"
    result <- decryptGPG "test-passphrase" key encrypted
    result `shouldBe` Right expected

  it "fails with a wrong passphrase" $ do
    key <- fixture "test-private-key.asc"
    encrypted <- fixture "encrypted-for-test-key.gpg"
    result <- decryptGPG "wrong-passphrase" key encrypted
    result `shouldSatisfy` isLeft

  it "fails when the key is not a key" $ do
    encrypted <- fixture "encrypted-for-test-key.gpg"
    result <- decryptGPG "test-passphrase" "this is not a key" encrypted
    result `shouldSatisfy` isLeft

  it "fails on data encrypted for another key" $ do
    key <- fixture "test-private-key.asc"
    encrypted <- fixture "encrypted-for-other-key.gpg"
    result <- decryptGPG "test-passphrase" key encrypted
    result `shouldSatisfy` isLeft

  it "fails on data that is not encrypted" $ do
    key <- fixture "test-private-key.asc"
    plain <- fixture "plaintext.txt"
    result <- decryptGPG "test-passphrase" key plain
    result `shouldSatisfy` isLeft
