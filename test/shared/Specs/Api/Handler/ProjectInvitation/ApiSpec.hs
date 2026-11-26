module Specs.Api.Handler.ProjectInvitation.ApiSpec where

import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)

import Specs.Api.Handler.Common
import Specs.Api.Handler.ProjectInvitation.Detail_Accept_POST
import Specs.Api.Handler.ProjectInvitation.Detail_GET

projectInvitationAPI serverContext requestContext =
  with (startWebApp serverContext requestContext) $
    describe "PROJECT INVITATION API Spec" $ do
      detail_GET requestContext
      detail_accept_POST requestContext
