module Specs.Util.HttpSpec where

import Test.Hspec hiding (shouldBe)
import Test.Hspec.Expectations.Pretty

import Shared.Util.Http

httpSpec =
  describe "Http" $ do
    describe "attachmentContentDisposition" $ do
      it "keeps an ASCII name" $
        attachmentContentDisposition "report.pdf" `shouldBe` "attachment; filename=\"report.pdf\"; filename*=UTF-8''report.pdf"
      it "keeps a non-ASCII name only in the percent-encoded filename*" $
        attachmentContentDisposition "Zoë.html" `shouldBe` "attachment; filename=\"Zo.html\"; filename*=UTF-8''Zo%C3%AB.html"
      it "drops quotes from the fallback name" $
        attachmentContentDisposition " my \"final\" report.pdf " `shouldBe` "attachment; filename=\"my final report.pdf\"; filename*=UTF-8''my%20%22final%22%20report.pdf"
      it "collapses the spaces around a dropped character in the fallback name" $
        attachmentContentDisposition "Survey — PDF.pdf" `shouldBe` "attachment; filename=\"Survey PDF.pdf\"; filename*=UTF-8''Survey%20%E2%80%94%20PDF.pdf"
    describe "maskQueryString" $ do
      it "masks the Authorization parameter" $
        maskQueryString "?Authorization=Bearer%20eyJhbGciOi.x.y" `shouldBe` "?Authorization=***"
      it "keeps the other parameters" $
        maskQueryString "?q=abc&Authorization=Bearer%20token&page=2" `shouldBe` "?q=abc&Authorization=***&page=2"
      it "masks the code and ID token of an OpenID callback" $
        maskQueryString "?code=onetime&state=signed&session_state=session&id_token=eyJ.x.y"
          `shouldBe` "?code=***&state=signed&session_state=session&id_token=***"
      it "masks the hash of a password reset link" $
        maskQueryString "?hash=4b1f2c" `shouldBe` "?hash=***"
      it "masks the SAML response of a redirect binding" $
        maskQueryString "?SAMLResponse=signed-assertion&RelayState=abc"
          `shouldBe` "?SAMLResponse=***&RelayState=abc"
      it "keeps a parameter that only starts like a masked one" $
        maskQueryString "?codeName=abc&hashes=2" `shouldBe` "?codeName=abc&hashes=2"
      it "keeps a query without Authorization" $
        maskQueryString "?q=abc&size=10" `shouldBe` "?q=abc&size=10"
      it "keeps an empty query" $
        maskQueryString "" `shouldBe` ""
