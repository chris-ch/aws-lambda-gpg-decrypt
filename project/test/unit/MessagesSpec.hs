module MessagesSpec (spec) where

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Data.Text as T
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

import qualified AWSEvent
import GPGDecryption
    ( DecryptionRequest(..), DecryptionResponse(..), GpgKeySecret(..)
    , deprecatedRequestFields, handleDecrypt, parseGpgKeySecret )

-- | An SQS event as delivered to Lambda (trimmed to the fields we read).
sqsEvent :: BLC.ByteString
sqsEvent = BLC.pack $ unlines
  [ "{\"Records\": [{"
  , "  \"messageId\": \"059f36b4-87a3-44ab-83d2-661975830a7d\","
  , "  \"receiptHandle\": \"AQEBwJnKyrHigUMZj6rYigCgxlaS3SLy0a\","
  , "  \"body\": \"{\\\"s3_input_path\\\": \\\"s3://in/a.pgp\\\", \\\"s3_output_path\\\": \\\"s3://out/a.xml\\\"}\","
  , "  \"attributes\": {"
  , "    \"ApproximateReceiveCount\": \"1\","
  , "    \"SentTimestamp\": \"1545082649183\","
  , "    \"SenderId\": \"AIDAIENQZJOLO23YVJ4VO\","
  , "    \"ApproximateFirstReceiveTimestamp\": \"1545082649185\""
  , "  },"
  , "  \"messageAttributes\": {},"
  , "  \"md5OfBody\": \"e4e68fb7bd0e697a0ae8f1bb342846b3\","
  , "  \"eventSource\": \"aws:sqs\","
  , "  \"eventSourceARN\": \"arn:aws:sqs:us-east-2:123456789012:my-queue\","
  , "  \"awsRegion\": \"us-east-2\""
  , "}]}"
  ]

requestValue :: BLC.ByteString -> A.Value
requestValue = maybe (error "test JSON does not parse") id . A.decode

spec :: Spec
spec = do
  describe "DecryptionRequest" $ do
    it "parses a message body" $
      A.decode "{\"s3_input_path\": \"s3://in/a.pgp\", \"s3_output_path\": \"s3://out/a.xml\"}"
        `shouldBe` Just (DecryptionRequest "s3://in/a.pgp" "s3://out/a.xml")

    it "still accepts old messages carrying key path and passphrase (ignored)" $
      A.decode "{\"s3_input_path\": \"s3://in/a.pgp\", \"s3_gpg_key_path\": \"s3://k/key\", \
               \\"passphrase\": \"old\", \"s3_output_path\": \"s3://out/a.xml\"}"
        `shouldBe` Just (DecryptionRequest "s3://in/a.pgp" "s3://out/a.xml")

    it "rejects a message without output path" $
      (A.decode "{\"s3_input_path\": \"s3://in/a.pgp\"}" :: Maybe DecryptionRequest)
        `shouldBe` Nothing

  describe "deprecatedRequestFields" $ do
    it "is empty for a current message" $
      deprecatedRequestFields (requestValue "{\"s3_input_path\": \"s3://in/a\", \"s3_output_path\": \"s3://out/a\"}")
        `shouldBe` []

    it "names the old fields a message still carries" $
      deprecatedRequestFields (requestValue "{\"s3_input_path\": \"s3://in/a\", \"s3_gpg_key_path\": \"s3://k/key\", \
                                            \\"passphrase\": \"old\", \"s3_output_path\": \"s3://out/a\"}")
        `shouldBe` ["s3_gpg_key_path", "passphrase"]

    it "is empty for a body that is not an object" $
      deprecatedRequestFields (A.String "passphrase") `shouldBe` []

  describe "GpgKeySecret" $ do
    it "parses the secret string" $ do
      let parsed = parseGpgKeySecret "{\"private_key\": \"KEY\", \"passphrase\": \"PASS\"}"
      fmap privateKey parsed `shouldBe` Right "KEY"
      fmap keyPassphrase parsed `shouldBe` Right "PASS"

    it "rejects a secret without passphrase" $
      parseGpgKeySecret "{\"private_key\": \"KEY\"}" `shouldSatisfy` isLeft

    it "does not quote the secret in its error message" $
      case parseGpgKeySecret "{\"private_key\": \"TOP-SECRET-KEY\", \"passphrase\": 42}" of
        Left err -> err `shouldSatisfy` (not . ("TOP-SECRET" `isInfixOf`))
        Right _ -> fail "expected a parse error"

    it "never shows the key or passphrase" $
      show (GpgKeySecret "TOP-SECRET-KEY" "TOP-SECRET-PASS")
        `shouldSatisfy` (not . ("TOP-SECRET" `isInfixOf`))

  describe "SQS event" $ do
    it "parses records and their body" $
      case A.eitherDecode sqsEvent of
        Right (AWSEvent.RecordSet [record]) -> do
          AWSEvent.messageId record `shouldBe` "059f36b4-87a3-44ab-83d2-661975830a7d"
          A.decode (BLC.pack . T.unpack $ AWSEvent.body record)
            `shouldBe` Just (DecryptionRequest "s3://in/a.pgp" "s3://out/a.xml")
        other -> fail $ "unexpected parse result: " <> show other

    it "handleDecrypt reports an event that is not from SQS" $ do
      responses <- handleDecrypt (A.object ["foo" A..= ("bar" :: T.Text)])
      case responses of
        [DecryptionError msg] -> T.unpack msg `shouldSatisfy` ("failed to parse input event" `isInfixOf`)
        other -> fail $ "unexpected response: " <> show other
