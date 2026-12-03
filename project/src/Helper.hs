module Helper (toCamel, toSnake, today, formatDate, writeToS3, loadFromS3, loadContentFromS3, loadSecretString, parseS3Uri, newAwsEnv, parseEndpointUrl) where

import qualified Data.Functor as F
import qualified Data.Text as T

import GHC.Unicode ( toUpper, isUpper )
import Data.List (foldl')
import Data.Char (toLower)
import Data.Time.Clock ( getCurrentTime, UTCTime (utctDay) )
import Data.Time.Calendar ( toGregorian )
import Text.Printf (printf)
import Amazonka.S3.PutObject (putObject_contentType)
import Amazonka.S3.GetObject (getObjectResponse_body)

import qualified Data.ByteString.Char8 as BSC
import qualified Amazonka as AWS
import qualified Amazonka.S3 as S3
import qualified Control.Lens as CL
import qualified Data.Conduit.Binary as CB
import qualified Control.Monad.Trans.Resource as MTR
import Control.Monad.Trans.Resource (ResourceT)
import qualified Data.ByteString as BS
import Amazonka.S3.Lens (putObject_contentEncoding)
import qualified Amazonka.SecretsManager.GetSecretValue as SM
import qualified Amazonka.Types as AWST
import Control.Monad.IO.Class (liftIO)
import Data.List (stripPrefix)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

toCamel :: String -> String
toCamel "" = ""
toCamel word = foldl' camelize [head word] $ zip (init word) (tail word)
    where
        camelize :: String -> (Char, Char) -> String
        camelize acc (prev, cur) = case (prev, cur) of
            ('_', _) -> acc ++ [toUpper cur]
            (_, '_') -> acc
            _ -> acc ++ [cur]

toSnake :: String -> String
toSnake "" = ""
toSnake word = foldl' snakize [] word
    where
        snakize :: String -> Char -> String
        snakize acc cur = if isUpper cur then acc ++ ['_'] ++ [toLower cur] else acc ++ [cur]

today :: IO (Integer, Int, Int) -- :: (year, month, day)
today = getCurrentTime F.<&> (toGregorian . utctDay)

-- Function to format a tuple (year, month, day) as Text
formatDate :: String -> (Integer, Int, Int) -> String
formatDate sep (year, month, day) = show year ++ sep ++ printf "%02d" month ++ sep ++ printf "%02d" day

-- | Creates the amazonka environment (credentials and region from the usual AWS sources).
--
-- When @AWS_ENDPOINT_URL@ is set (e.g. @http://localhost:5000@), every service is sent to
-- that endpoint, with path-style S3 addressing. This is for running against a local AWS
-- emulator such as moto; it is not set in production.
newAwsEnv :: IO AWS.Env
newAwsEnv = do
  env <- AWS.newEnv AWS.discover
  mbEndpointUrl <- lookupEnv "AWS_ENDPOINT_URL"
  case mbEndpointUrl of
    Nothing -> return env
    Just url -> case parseEndpointUrl url of
      Nothing -> fail $ "invalid AWS_ENDPOINT_URL: " <> show url
      Just (secure, host, port) ->
        return $ AWS.overrideService
          (\s -> (AWS.setEndpoint secure host port s) {AWST.s3AddressingStyle = AWST.S3AddressingStylePath})
          env

-- | Parses @http(s)://host[:port][/...]@ into (use HTTPS, host, port).
parseEndpointUrl :: String -> Maybe (Bool, BSC.ByteString, Int)
parseEndpointUrl url = do
  (secure, rest) <- case (stripPrefix "https://" url, stripPrefix "http://" url) of
    (Just r, _) -> Just (True, r)
    (_, Just r) -> Just (False, r)
    _ -> Nothing
  let (host, portPart) = break (== ':') (takeWhile (/= '/') rest)
  port <- case portPart of
    "" -> Just (if secure then 443 else 80)
    ':' : digits -> readMaybe digits
    _ -> Nothing
  if null host then Nothing else Just (secure, BSC.pack host, port)

writeToS3 :: T.Text -> T.Text -> BSC.ByteString -> T.Text -> IO ()
writeToS3 bucket filename content objectType = do
  env <- newAwsEnv
  let strictContent = BS.copy content  -- Ensure no lazy thunks or partial data
  let request = S3.newPutObject (S3.BucketName bucket) (S3.ObjectKey filename) (AWS.toBody strictContent)
              CL.& putObject_contentType CL.?~ objectType
              CL.& putObject_contentEncoding CL.?~ "binary"
  _ <- AWS.runResourceT $ AWS.send env request
  return ()

loadFromS3 :: T.Text -> T.Text -> ResourceT IO S3.GetObjectResponse
loadFromS3 bucket filename = do
  env <- liftIO newAwsEnv
  let
    request = S3.newGetObject (S3.BucketName bucket) (S3.ObjectKey filename)
  AWS.send env request

loadContentFromS3 :: T.Text -> T.Text -> IO BSC.ByteString
loadContentFromS3 bucket filename = MTR.runResourceT $ do
  response <- loadFromS3 bucket filename
  let
    body = CL.view getObjectResponse_body response :: AWS.ResponseBody
  content <- AWS.sinkBody body CB.sinkLbs
  return $ BSC.toStrict content

-- | Fetches the string value of a secret stored in AWS Secrets Manager
-- (secret name or ARN). Returns Nothing when the secret has no string value.
loadSecretString :: T.Text -> IO (Maybe T.Text)
loadSecretString secretId = do
  env <- newAwsEnv
  response <- AWS.runResourceT $ AWS.send env (SM.newGetSecretValue secretId)
  return $ CL.view SM.getSecretValueResponse_secretString response

-- | Splits @s3://bucket/key@ into (bucket, key). Both parts must be non-empty.
parseS3Uri :: T.Text -> Maybe (T.Text, T.Text)
parseS3Uri uri = do
    rest <- T.stripPrefix "s3://" uri
    let (bucket, slashKey) = T.breakOn "/" rest
    objectKey <- T.stripPrefix "/" slashKey
    if T.null bucket || T.null objectKey
        then Nothing
        else Just (bucket, objectKey)
