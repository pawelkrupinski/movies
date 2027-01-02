package controllers

import java.time.Clock

import models.Country
import play.api.test.Helpers
import services.auth.{AuthExchangeCodes, InMemoryAuthExchangeCodeStore}
import services.users.InMemoryUserRepository

/** A deployment's `/auth/sso` legs, over a user store and a code store of its own. */
object SsoDeployment {
  def of(country: Country, clock: Clock): (SsoController, InMemoryUserRepository, AuthExchangeCodes) = {
    val repository = new InMemoryUserRepository
    val codes      = new AuthExchangeCodes(new InMemoryAuthExchangeCodeStore(clock), clock)
    (new SsoController(Helpers.stubControllerComponents(), repository, codes, country, clock, urls = testsupport.RootUrls.siteUrls), repository, codes)
  }
}
