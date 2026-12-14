package app.controllers.helpers

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.time.Duration
import java.util.Base64
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

import app.models.access.JvmEntityAccess
import app.models.access.ModelFields
import app.models.user.User
import com.google.common.hash.Hashing
import hydro.common.time.Clock
import hydro.controllers.helpers.AuthenticatedAction
import hydro.models.access.DbQueryImplicits._
import play.api.Configuration
import play.api.libs.json._
import play.api.mvc._

import scala.util.Try

/**
 * Stateless HMAC-SHA256 authentication helper for the `/api/v1/` JSON & WebSocket API.
 *
 * Tokens use the dedicated `X-Piga-Token` header so they never collide with reverse-proxy `Authorization`
 * headers (e.g., Authelia / Nginx HTTP Basic Auth). Each token embeds a short SHA-256 prefix of the user's
 * `passwordHash` so changing a user's password immediately invalidates all issued mobile tokens with zero
 * database schema changes.
 */
object MobileTokenAuth {

  val tokenHeaderName: String = "X-Piga-Token"
  val tokenVersionPrefix: String = "v1"
  val tokenValidityDuration: Duration = Duration.ofDays(180)

  private val hmacAlgorithm: String = "HmacSHA256"

  case class IssuedToken(token: String, expiresAtEpochSec: Long)

  def issueToken(user: User)(implicit clock: Clock, playConfiguration: Configuration): IssuedToken = {
    val secretKey = requireSecretKey()
    val issuedAtEpochSec = clock.nowInstant.getEpochSecond
    val expiresAtEpochSec = issuedAtEpochSec + tokenValidityDuration.getSeconds

    val payloadJson = Json.stringify(
      Json.obj(
        "uid" -> user.id,
        "u" -> user.loginName,
        "pw" -> passwordBinding(user.passwordHash),
        "iat" -> issuedAtEpochSec,
        "exp" -> expiresAtEpochSec,
      )
    )
    val encodedPayload = Base64.getUrlEncoder
      .withoutPadding()
      .encodeToString(payloadJson.getBytes(StandardCharsets.UTF_8))
    val signingInput = s"$tokenVersionPrefix.$encodedPayload"
    val signature = computeHmac(secretKey, signingInput)
    val encodedSignature = Base64.getUrlEncoder.withoutPadding().encodeToString(signature)

    IssuedToken(
      token = s"$signingInput.$encodedSignature",
      expiresAtEpochSec = expiresAtEpochSec,
    )
  }

  def verifyToken(
      token: String
  )(implicit entityAccess: JvmEntityAccess, clock: Clock, playConfiguration: Configuration): Option[User] = {
    val secretKey = requireSecretKey()
    val parts = token.trim.split("\\.", -1)
    if (parts.length != 3 || parts(0) != tokenVersionPrefix) {
      return None
    }

    val signingInput = s"${parts(0)}.${parts(1)}"
    val providedSigOpt = Try(Base64.getUrlDecoder.decode(parts(2))).toOption
    val expectedSig = computeHmac(secretKey, signingInput)
    if (!providedSigOpt.exists(provided => MessageDigest.isEqual(expectedSig, provided))) {
      return None
    }

    val payloadJsonOpt = Try {
      val payloadBytes = Base64.getUrlDecoder.decode(parts(1))
      Json.parse(new String(payloadBytes, StandardCharsets.UTF_8))
    }.toOption

    for {
      payload <- payloadJsonOpt
      uid <- (payload \ "uid").asOpt[Long]
      loginName <- (payload \ "u").asOpt[String]
      pwBinding <- (payload \ "pw").asOpt[String]
      exp <- (payload \ "exp").asOpt[Long]
      if clock.nowInstant.getEpochSecond < exp
      user <- entityAccess.newQuerySync[User]().findOne(ModelFields.User.loginName === loginName)
      if user.id == uid
      if MessageDigest.isEqual(
        passwordBinding(user.passwordHash).getBytes(StandardCharsets.UTF_8),
        pwBinding.getBytes(StandardCharsets.UTF_8),
      )
    } yield user
  }

  /**
   * Authenticates an incoming API or WebSocket request.
   *
   * If `X-Piga-Token` is present, it is verified strictly (an invalid or expired header does NOT fall back
   * to `PLAY_SESSION`). If the header is absent, falls back to Piga's standard `PLAY_SESSION` cookie.
   */
  def authenticateRequest(
      request: RequestHeader
  )(implicit entityAccess: JvmEntityAccess, clock: Clock, playConfiguration: Configuration): Option[User] = {
    request.headers.get(tokenHeaderName) match {
      case Some(tokenHeader) => verifyToken(tokenHeader)
      case None              => AuthenticatedAction.getAuthenticatedUser(request)
    }
  }

  def errorJsonResult(status: Results#Status, errorCode: String, message: String): Result = {
    status(
      Json.obj(
        "source" -> "piga",
        "error" -> errorCode,
        "message" -> message,
      )
    )
  }

  def unauthorizedJsonResult(message: String = "Missing or invalid authentication"): Result = {
    errorJsonResult(Results.Unauthorized, "unauthorized", message)
  }

  def jsonApiAction[A](bodyParser: BodyParser[A])(
      block: User => Request[A] => Result
  )(implicit
      entityAccess: JvmEntityAccess,
      controllerComponents: ControllerComponents,
      playConfiguration: Configuration,
      clock: Clock,
  ): Action[A] = {
    controllerComponents.actionBuilder(bodyParser) { request =>
      val usedTokenHeader = request.headers.get(tokenHeaderName).isDefined
      authenticateRequest(request) match {
        case Some(user) =>
          val result = block(user)(request)
          if (usedTokenHeader) result
          else AuthenticatedAction.maybeRefreshSession(result, request)
        case None =>
          unauthorizedJsonResult()
      }
    }
  }

  def jsonApiAction(
      block: User => Request[AnyContent] => Result
  )(implicit
      entityAccess: JvmEntityAccess,
      controllerComponents: ControllerComponents,
      playConfiguration: Configuration,
      clock: Clock,
  ): Action[AnyContent] = {
    jsonApiAction(controllerComponents.parsers.defaultBodyParser)(block)
  }

  // **************** Private helpers **************** //
  private[helpers] def passwordBinding(passwordHash: String): String = {
    Hashing.sha256().hashString(passwordHash, StandardCharsets.UTF_8).toString.take(16)
  }

  private def computeHmac(secretKey: String, data: String): Array[Byte] = {
    val mac = Mac.getInstance(hmacAlgorithm)
    mac.init(new SecretKeySpec(secretKey.getBytes(StandardCharsets.UTF_8), hmacAlgorithm))
    mac.doFinal(data.getBytes(StandardCharsets.UTF_8))
  }

  private def requireSecretKey()(implicit playConfiguration: Configuration): String = {
    val secretKey = playConfiguration
      .getOptional[String]("play.http.secret.key")
      .getOrElse(throw new IllegalStateException("Missing configuration key 'play.http.secret.key'"))
    require(secretKey.nonEmpty, "Configuration key 'play.http.secret.key' must be non-empty")
    secretKey
  }
}
