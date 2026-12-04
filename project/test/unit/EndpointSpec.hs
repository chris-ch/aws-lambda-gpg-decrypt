module EndpointSpec (spec) where

import Test.Hspec (Spec, describe, it, shouldBe)

import Helper (parseEndpointUrl)

spec :: Spec
spec = describe "parseEndpointUrl (AWS_ENDPOINT_URL)" $ do
  it "parses http with port" $
    parseEndpointUrl "http://gpg-decrypt-moto:5000" `shouldBe` Just (False, "gpg-decrypt-moto", 5000)

  it "defaults the port from the scheme" $ do
    parseEndpointUrl "http://localhost" `shouldBe` Just (False, "localhost", 80)
    parseEndpointUrl "https://example.com" `shouldBe` Just (True, "example.com", 443)

  it "ignores a trailing path" $
    parseEndpointUrl "http://localhost:5000/" `shouldBe` Just (False, "localhost", 5000)

  it "rejects other schemes, missing host and bad ports" $ do
    parseEndpointUrl "localhost:5000" `shouldBe` Nothing
    parseEndpointUrl "ftp://localhost" `shouldBe` Nothing
    parseEndpointUrl "http://:5000" `shouldBe` Nothing
    parseEndpointUrl "http://localhost:port" `shouldBe` Nothing

  it "rejects ports outside 1..65535" $ do
    parseEndpointUrl "http://localhost:0" `shouldBe` Nothing
    parseEndpointUrl "http://localhost:-1" `shouldBe` Nothing
    parseEndpointUrl "http://localhost:65536" `shouldBe` Nothing
    parseEndpointUrl "http://localhost:18446744073709551617" `shouldBe` Nothing
    parseEndpointUrl "http://localhost:65535" `shouldBe` Just (False, "localhost", 65535)

  it "rejects IPv6 literals and user-info, which are not supported" $ do
    parseEndpointUrl "http://[::1]:5000" `shouldBe` Nothing
    parseEndpointUrl "http://user@localhost:5000" `shouldBe` Nothing
