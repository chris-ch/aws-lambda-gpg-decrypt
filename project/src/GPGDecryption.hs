module GPGDecryption (
    handleDecrypt, DecryptionRequest(..), DecryptionResponse(..), GpgKeySecret(..),
    decryptGPG, processRecord, loadGpgKeySecret, parseGpgKeySecret, gpgKeySecretIdEnvVar,
    deprecatedRequestFields
) where

import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text.IO as TIO
import System.IO (hFlush, stderr)

import qualified AWSEvent (RecordSet(..), Record(..))
import System.IO.Temp (withSystemTempDirectory)
import qualified Data.ByteString as BS

import System.FilePath ((</>))

import Control.Monad (forM)
import qualified Data.ByteString.Lazy as BSL
import System.Exit (die)
import qualified Data.Text.Encoding as T
import Data.Aeson (Options(fieldLabelModifier))
import Data.String (fromString)

import System.Environment (lookupEnv)

import qualified Helper (loadContentFromS3, writeToS3, parseS3Uri, loadSecretString)

import GPGme (setPassphraseCallback, withCtx, Ctx, Encrypted, Protocol (OpenPGP), importKeyFromFile, decrypt)


data DecryptionResponse = DecryptionComplete T.Text | DecryptionError T.Text
    deriving (Show, Eq, Generic)
instance A.ToJSON DecryptionResponse

data DecryptionRequest = DecryptionRequest
    { s3InputPath  :: T.Text
    , s3OutputPath :: T.Text
    } deriving (Show, Eq, Generic)

-- | Fields of the old request format that are no longer used. A message carrying
-- them comes from a producer that has not been migrated (and may hold a passphrase).
deprecatedRequestFields :: A.Value -> [T.Text]
deprecatedRequestFields (A.Object o) =
    [ field | field <- ["s3_gpg_key_path", "passphrase"], KM.member (fromString $ T.unpack field) o ]
deprecatedRequestFields _ = []

camelToSnake :: String -> String
camelToSnake = A.camelTo2 '_'

instance A.FromJSON DecryptionRequest where
    parseJSON = A.genericParseJSON A.defaultOptions { fieldLabelModifier = camelToSnake }

instance A.ToJSON DecryptionRequest where
    toJSON = A.genericToJSON A.defaultOptions { fieldLabelModifier = camelToSnake }

-- | Private key material stored in AWS Secrets Manager, as a JSON secret string:
--
-- > {"private_key": "-----BEGIN PGP PRIVATE KEY BLOCK-----\n...", "passphrase": "..."}
data GpgKeySecret = GpgKeySecret
    { privateKey    :: T.Text
    , keyPassphrase :: T.Text
    }

-- Deliberately hides the key material so it never ends up in logs.
instance Show GpgKeySecret where
    show _ = "GpgKeySecret <redacted>"

instance A.FromJSON GpgKeySecret where
    parseJSON = A.withObject "GpgKeySecret" $ \o ->
        GpgKeySecret <$> o A..: "private_key" <*> o A..: "passphrase"

-- | Name of the environment variable holding the Secrets Manager secret id (name or ARN).
gpgKeySecretIdEnvVar :: String
gpgKeySecretIdEnvVar = "GPG_KEY_SECRET_ID"

-- | Parses the secret string. The error message never quotes the secret's content.
parseGpgKeySecret :: T.Text -> Either String GpgKeySecret
parseGpgKeySecret secretString =
    case A.eitherDecodeStrict (T.encodeUtf8 secretString) of
        -- aeson's error may quote secret content: do not pass it on
        Left _ -> Left "not a JSON object with \"private_key\" and \"passphrase\" fields"
        Right secret -> Right secret

-- | Loads the GPG private key and its passphrase from AWS Secrets Manager.
loadGpgKeySecret :: T.Text -> IO GpgKeySecret
loadGpgKeySecret secretId = do
    mbSecretString <- Helper.loadSecretString secretId
    case mbSecretString of
        Nothing -> die $ "secret " <> show secretId <> " has no string value"
        Just secretString ->
            either (\err -> die $ "secret " <> show secretId <> " is " <> err) return
                (parseGpgKeySecret secretString)

withPassphraseCb :: Ctx -> String -> IO ()
withPassphraseCb ctx passphrase = do
  setPassphraseCallback ctx (Just callback)
  where
    callback _ _ _ = return (Just passphrase)

-- | Decrypts with the given (ASCII-armored or binary) private key and passphrase,
-- in a throw-away GnuPG home directory.
decryptGPG :: T.Text -> BS.ByteString -> Encrypted -> IO (Either T.Text BS.ByteString)
decryptGPG passphrase keyFileData encryptedData = do
      withSystemTempDirectory "gpg-temp-homedir" $ \tempDir -> do
        let
            privateKeyPath = tempDir </> "private.key"

        BS.writeFile privateKeyPath keyFileData
        withCtx tempDir "C" OpenPGP $ \ctx -> do
            withPassphraseCb ctx (T.unpack passphrase)

            mbImportError <- importKeyFromFile ctx privateKeyPath
            case mbImportError of
                Just importError ->
                    return $ Left $ "failed to import private key (" <> T.pack (show importError) <> ")"
                Nothing -> do
                    logMessage "private key imported"
                    result <- decrypt ctx encryptedData
                    return $ case result of
                        Left err -> Left $ "decryption failed: " <> T.pack (show err)
                        Right decrypted -> Right decrypted

processRecord :: GpgKeySecret -> DecryptionRequest -> IO DecryptionResponse
processRecord keySecret request =  do
        let
            mbInputPath = Helper.parseS3Uri $ s3InputPath request
            mbOutputPath = Helper.parseS3Uri $ s3OutputPath request
        case (mbInputPath, mbOutputPath) of
            (Just (inputBucket, inputPath), Just (outputBucket, outputPath)) -> do
                logMessage $ T.pack "loading encrypted object: " <> T.pack (show inputPath) <> " from bucket " <> T.pack (show inputBucket)
                encrypted <- Helper.loadContentFromS3 inputBucket inputPath
                decryptResult <- decryptGPG (keyPassphrase keySecret) (T.encodeUtf8 $ privateKey keySecret) encrypted
                decrypted <- either (die . T.unpack) return decryptResult
                logMessage $ T.pack "saving decrypted object: " <> T.pack (show outputPath)
                Helper.writeToS3 outputBucket outputPath decrypted "application/octet-stream"
                return $ DecryptionComplete $ "decryption saved to " <> outputBucket <> " as object " <> outputPath
            _ -> die $ "unrecognized request: " <> show request

-- | Lambda handler for an SQS event. Message bodies are never logged: messages from
-- producers on the old format carry a passphrase.
handleDecrypt :: A.Value -> IO [DecryptionResponse]
handleDecrypt sqsEvent = do

    -- First parse the outer structure
    case A.fromJSON sqsEvent of
        A.Success (AWSEvent.RecordSet records) -> do
            logMessage $ "processing SQS event with " <> T.pack (show $ length records)
                <> " message(s): " <> T.intercalate ", " (map AWSEvent.messageId records)
            mbSecretId <- lookupEnv gpgKeySecretIdEnvVar
            secretId <- maybe (die $ "environment variable " <> gpgKeySecretIdEnvVar <> " is not set") (return . T.pack) mbSecretId
            logMessage $ "loading private key from Secrets Manager: " <> secretId
            keySecret <- loadGpgKeySecret secretId

            -- For each record, parse the body field which contains JSON string
            forM records $ \record -> do
                let
                    msgId = AWSEvent.messageId record
                    body = (BSL.fromStrict . T.encodeUtf8 . AWSEvent.body) record
                case A.decode body of
                    Nothing -> die $ "message " <> T.unpack msgId <> ": body is not valid JSON"
                    Just bodyValue -> do
                        case deprecatedRequestFields bodyValue of
                            [] -> return ()
                            fields -> logMessage $ "WARNING message " <> msgId
                                <> " uses the old request format (" <> T.intercalate ", " fields
                                <> "): these fields are ignored, the key comes from Secrets Manager."
                                <> " Update the producer, and rotate the passphrase if it was sent."
                        case A.fromJSON bodyValue of
                            A.Error err -> die $ "message " <> T.unpack msgId <> ": invalid request: " <> err
                            A.Success req -> processRecord keySecret req

        A.Error err -> do
            logMessage $ "failed to parse input event: " <> T.pack err
            return [DecryptionError $ "failed to parse input event: " <> T.pack err]

-- | Writes one log line to stderr (which Lambda sends to CloudWatch), flushed right away
-- so that no line is lost if the process stops.
logMessage :: T.Text -> IO ()
logMessage msg = TIO.hPutStrLn stderr msg >> hFlush stderr
