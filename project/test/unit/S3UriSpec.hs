module S3UriSpec (spec) where

import Test.Hspec (Spec, describe, it, shouldBe)

import Helper (parseS3Uri)

spec :: Spec
spec = describe "parseS3Uri" $ do
  it "splits bucket and key" $
    parseS3Uri "s3://my-bucket/report.xml" `shouldBe` Just ("my-bucket", "report.xml")

  it "keeps nested keys whole" $
    parseS3Uri "s3://my-bucket/a/b/c.pgp" `shouldBe` Just ("my-bucket", "a/b/c.pgp")

  it "rejects a missing s3:// prefix" $ do
    parseS3Uri "my-bucket/report.xml" `shouldBe` Nothing
    parseS3Uri "https://my-bucket/report.xml" `shouldBe` Nothing

  it "rejects a bucket without key" $ do
    parseS3Uri "s3://my-bucket" `shouldBe` Nothing
    parseS3Uri "s3://my-bucket/" `shouldBe` Nothing

  it "rejects an empty bucket" $
    parseS3Uri "s3:///report.xml" `shouldBe` Nothing
