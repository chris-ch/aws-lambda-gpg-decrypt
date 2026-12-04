module AWSSpec (spec) where

import qualified Amazonka as AWS
import qualified Amazonka.S3 as S3
import Amazonka.S3.CreateBucket (newCreateBucket)
import Amazonka.SecretsManager.CreateSecret (newCreateSecret, createSecret_secretString)
import qualified Control.Lens as CL
import Control.Monad (void)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Environment (setEnv)
import System.FilePath ((</>))
import Test.Hspec (Spec, anyException, beforeAll, describe, it, shouldBe, shouldReturn, shouldThrow)

import GPGDecryption
    ( DecryptionRequest(..), DecryptionResponse(..), GpgKeySecret(..)
    , gpgKeySecretIdEnvVar, handleDecrypt, loadGpgKeySecret, processRecord )
import Helper (loadContentFromS3, newAwsEnv, writeToS3)

-- | Resources created for one test run. Names are unique per run, so a long-running
-- emulator can be reused.
data Fixture = Fixture
    { bucket    :: T.Text
    , secretId  :: T.Text
    , plaintext :: BS.ByteString
    }

fixtureFile :: FilePath -> IO BS.ByteString
fixtureFile name = BS.readFile ("test" </> "fixtures" </> name)

encryptedKey :: T.Text
encryptedKey = "encrypted/message.gpg"

-- | Creates a bucket holding the encrypted fixture, and a secret holding the test key.
setup :: IO Fixture
setup = do
    runId <- T.pack . show . (round :: Double -> Integer) . (* 1000) . realToFrac <$> getPOSIXTime
    let fixture = Fixture ("gpg-decrypt-test-" <> runId) ("gpg-decrypt/test-key-" <> runId) ""
    key <- fixtureFile "test-private-key.asc"
    encrypted <- fixtureFile "encrypted-for-test-key.gpg"
    expected <- fixtureFile "plaintext.txt"
    let secretString = TE.decodeUtf8 . BSL.toStrict . A.encode $
            A.object ["private_key" A..= TE.decodeUtf8 key, "passphrase" A..= ("test-passphrase" :: T.Text)]
    env <- newAwsEnv
    AWS.runResourceT $ do
        void $ AWS.send env (newCreateBucket (S3.BucketName $ bucket fixture))
        void $ AWS.send env (newCreateSecret (secretId fixture) CL.& createSecret_secretString CL.?~ secretString)
    writeToS3 (bucket fixture) encryptedKey encrypted "application/octet-stream"
    return fixture { plaintext = expected }

s3Path :: Fixture -> T.Text -> T.Text
s3Path fixture key = "s3://" <> bucket fixture <> "/" <> key

-- | An SQS event with one message (whose body is the given JSON), as Lambda delivers it.
sqsEvent :: A.Value -> A.Value
sqsEvent body = A.object
    [ "Records" A..=
        [ A.object
            [ "messageId" A..= ("1" :: T.Text)
            , "receiptHandle" A..= ("handle" :: T.Text)
            , "body" A..= (TE.decodeUtf8 . BSL.toStrict . A.encode) body
            , "attributes" A..= A.object
                [ "ApproximateReceiveCount" A..= ("1" :: T.Text)
                , "SentTimestamp" A..= ("0" :: T.Text)
                , "SenderId" A..= ("test" :: T.Text)
                , "ApproximateFirstReceiveTimestamp" A..= ("0" :: T.Text)
                ]
            , "messageAttributes" A..= A.object []
            , "md5OfBody" A..= ("" :: T.Text)
            , "eventSource" A..= ("aws:sqs" :: T.Text)
            , "eventSourceARN" A..= ("arn:aws:sqs:us-east-1:000000000000:test" :: T.Text)
            , "awsRegion" A..= ("us-east-1" :: T.Text)
            ]
        ]
    ]

spec :: Spec
spec = beforeAll setup $ describe "AWS integration (emulator)" $ do
    it "loads the key secret from Secrets Manager" $ \fixture -> do
        keySecret <- loadGpgKeySecret (secretId fixture)
        keyPassphrase keySecret `shouldBe` "test-passphrase"
        T.isInfixOf "BEGIN PGP PRIVATE KEY BLOCK" (privateKey keySecret) `shouldBe` True

    it "fails on a secret that does not exist" $ \_ ->
        loadGpgKeySecret "gpg-decrypt/does-not-exist" `shouldThrow` anyException

    it "writes and reads back an S3 object" $ \fixture -> do
        writeToS3 (bucket fixture) "round-trip/data.bin" "\0\1\2binary" "application/octet-stream"
        loadContentFromS3 (bucket fixture) "round-trip/data.bin" `shouldReturn` "\0\1\2binary"

    it "fails on an S3 object that does not exist" $ \fixture ->
        loadContentFromS3 (bucket fixture) "does/not/exist" `shouldThrow` anyException

    it "processRecord decrypts an S3 object into another" $ \fixture -> do
        keySecret <- loadGpgKeySecret (secretId fixture)
        let request = DecryptionRequest (s3Path fixture encryptedKey) (s3Path fixture "decrypted/by-record.txt")
        result <- processRecord keySecret request
        result `shouldBe` DecryptionComplete ("decryption saved to " <> bucket fixture <> " as object decrypted/by-record.txt")
        loadContentFromS3 (bucket fixture) "decrypted/by-record.txt" `shouldReturn` plaintext fixture

    it "handleDecrypt processes an SQS event end to end" $ \fixture -> do
        setEnv gpgKeySecretIdEnvVar (T.unpack $ secretId fixture)
        let request = DecryptionRequest (s3Path fixture encryptedKey) (s3Path fixture "decrypted/by-event.txt")
        responses <- handleDecrypt (sqsEvent $ A.toJSON request)
        responses `shouldBe` [DecryptionComplete ("decryption saved to " <> bucket fixture <> " as object decrypted/by-event.txt")]
        loadContentFromS3 (bucket fixture) "decrypted/by-event.txt" `shouldReturn` plaintext fixture

    it "handleDecrypt still processes an old-format message, ignoring its key fields" $ \fixture -> do
        setEnv gpgKeySecretIdEnvVar (T.unpack $ secretId fixture)
        let body = A.object
                [ "s3_input_path" A..= s3Path fixture encryptedKey
                , "s3_gpg_key_path" A..= s3Path fixture "no/such/key"
                , "passphrase" A..= ("wrong-and-ignored" :: T.Text)
                , "s3_output_path" A..= s3Path fixture "decrypted/old-format.txt"
                ]
        responses <- handleDecrypt (sqsEvent body)
        responses `shouldBe` [DecryptionComplete ("decryption saved to " <> bucket fixture <> " as object decrypted/old-format.txt")]
        loadContentFromS3 (bucket fixture) "decrypted/old-format.txt" `shouldReturn` plaintext fixture
