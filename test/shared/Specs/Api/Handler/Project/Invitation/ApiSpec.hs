module Specs.Api.Handler.Project.Invitation.ApiSpec where

import Test.Hspec

import Specs.Api.Handler.Project.Invitation.Detail_Resend_POST

projectInvitationAPI requestContext =
  describe "PROJECT INVITATION API Spec" $
    detail_resend_POST requestContext
