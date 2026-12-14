package app.controllers

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import java.time.Duration
import java.time.Instant
import java.util.Locale
import java.util.zip.GZIPOutputStream

import akka.stream.scaladsl._
import akka.util.ByteString
import app.AppVersion
import app.api.ScalaJsApi.HydroPushSocketPacket.EntityModificationsWithToken
import app.controllers.helpers.JsonApiCodec
import app.controllers.helpers.JsonApiCodec.ForbiddenEntityModificationException
import app.controllers.helpers.MobileTokenAuth
import app.models.access.JvmEntityAccess
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import app.models.document.TaskEntity
import app.models.user.User
import app.models.user.Users
import com.google.inject.Inject
import hydro.api.EntityPermissions
import hydro.common.UpdateTokens.toInstant
import hydro.common.UpdateTokens.toUpdateToken
import hydro.common.publisher.Publishers
import hydro.common.time.Clock
import hydro.models.modification.EntityModification
import hydro.models.modification.EntityModificationEntity
import hydro.models.slick.SlickUtils.dbApi._
import hydro.models.slick.SlickUtils.dbRun
import hydro.models.slick.SlickUtils.instantToSqlTimestampMapper
import hydro.models.slick.StandardSlickEntityTableDefs.EntityModificationEntityDef
import org.reactivestreams.Publisher
import play.api.Configuration
import play.api.i18n.I18nSupport
import play.api.i18n.MessagesApi
import play.api.libs.json._
import play.api.libs.mailer.Email
import play.api.libs.mailer.MailerClient
import play.api.mvc._

import scala.collection.immutable.Seq
import scala.concurrent.Await
import scala.concurrent.Future
import scala.concurrent.duration.{Duration => ScalaDuration}
import scala.concurrent.duration._
import scala.util.Failure
import scala.util.Success
import scala.util.Try

/**
 * JSON HTTP & WebSocket API for native mobile clients (such as the Piga Android app).
 */
final class JsonApi @Inject() (implicit
    override val messagesApi: MessagesApi,
    components: ControllerComponents,
    clock: Clock,
    entityAccess: JvmEntityAccess,
    entityPermissions: EntityPermissions,
    playConfiguration: Configuration,
    mailerClient: MailerClient,
) extends AbstractController(components)
    with I18nSupport {

  // Safe margin inside `StandardActions.clearOldEntityModifications`'s 182-day retention window.
  private val maxIncrementalSyncAge: Duration = Duration.ofDays(150)
  private val apiVersion: Int = 1
  private val gzipMinBytes: Int = 512
  private val maxModificationsPayloadBytes: Long = 2L * 1024 * 1024

  // **************** Auth endpoints **************** //
  def login: Action[String] = Action(parse.tolerantText) { request =>
    parseJsonObject(request.body) match {
      case Left(errResult) => errResult
      case Right(json) =>
        val loginNameOpt = (json \ "loginName").asOpt[String].filter(_.nonEmpty)
        val passwordOpt = (json \ "password").asOpt[String]
        (loginNameOpt, passwordOpt) match {
          case (Some(loginName), Some(password)) =>
            if (Users.authenticate(loginName, password)) {
              entityAccess.newQuerySync[User]().data().find(_.loginName == loginName) match {
                case Some(user) =>
                  val issued = MobileTokenAuth.issueToken(user)
                  Ok(tokenResponseJson(issued, user))
                case None =>
                  MobileTokenAuth.errorJsonResult(
                    Unauthorized,
                    "invalid_credentials",
                    "Invalid username or password",
                  )
              }
            } else {
              maybeSendLoginFailedEmail(Some(loginName), Some(password))
              MobileTokenAuth.errorJsonResult(
                Unauthorized,
                "invalid_credentials",
                "Invalid username or password",
              )
            }
          case _ =>
            MobileTokenAuth.errorJsonResult(
              BadRequest,
              "bad_request",
              "Fields 'loginName' (non-empty string) and 'password' (string) are required",
            )
        }
    }
  }

  def refresh: Action[AnyContent] = MobileTokenAuth.jsonApiAction { implicit user => _ =>
    val issued = MobileTokenAuth.issueToken(user)
    Ok(tokenResponseJson(issued, user))
  }

  def me: Action[AnyContent] = MobileTokenAuth.jsonApiAction { implicit user => _ =>
    Ok(
      Json.obj(
        "user" -> JsonApiCodec.userToJson(user),
        "serverVersion" -> AppVersion.versionString,
        "apiVersion" -> apiVersion,
      )
    )
  }

  // **************** Sync endpoints **************** //
  def syncFull: Action[AnyContent] = MobileTokenAuth.jsonApiAction { implicit user => implicit request =>
    // Capture nextUpdateToken BEFORE querying entities so concurrent edits are never missed;
    // all modifications are idempotent on replay.
    val nextUpdateToken = toUpdateToken(clock.nowInstant)

    val documents = entityAccess
      .newQuerySync[DocumentEntity]()
      .data()
      .filter(entityPermissions.isAllowedToRead)
    val permissions = entityAccess
      .newQuerySync[DocumentPermissionAndPlacement]()
      .data()
      .filter(perm => perm.userId == user.id && entityPermissions.isAllowedToRead(perm))
    val tasks = entityAccess
      .newQuerySync[TaskEntity]()
      .data()
      .filter(entityPermissions.isAllowedToRead)

    okJson(
      Json.obj(
        "user" -> JsonApiCodec.userToJson(user),
        "documents" -> JsArray(documents.map(JsonApiCodec.documentToJson)),
        "documentPermissions" -> JsArray(permissions.map(JsonApiCodec.documentPermissionToJson)),
        "tasks" -> JsArray(tasks.map(JsonApiCodec.taskToJson)),
        "nextUpdateToken" -> nextUpdateToken,
      )
  )
  }

  def syncChanges(since: Option[String]): Action[AnyContent] = MobileTokenAuth.jsonApiAction {
    implicit user => implicit request =>
      since match {
        case None =>
          MobileTokenAuth.errorJsonResult(
            BadRequest,
            "bad_request",
            "Missing required query parameter 'since'",
          )
        case Some(sinceToken) =>
          Try(toInstant(sinceToken)) match {
            case Failure(_) =>
              MobileTokenAuth.errorJsonResult(
                BadRequest,
                "bad_request",
                s"Malformed update token: '$sinceToken'",
              )
            case Success(sinceInstant) =>
              if (isTooOldForIncrementalSync(sinceInstant)) {
                okJson(
                  Json.obj(
                    "fullSyncRequired" -> true,
                    "modifications" -> JsArray(),
                    "nextUpdateToken" -> JsNull,
                  )
                )
              } else {
                val modificationsAndToken = queryModificationsSince(sinceInstant)
                val modifications: Seq[EntityModification] = modificationsAndToken._1
                val nextUpdateToken: String = modificationsAndToken._2
                okJson(
                  Json.obj(
                    "fullSyncRequired" -> false,
                    "modifications" -> JsArray(modifications.flatMap(JsonApiCodec.modificationToJson)),
                    "nextUpdateToken" -> nextUpdateToken,
                  )
                )
              }
          }
      }
  }

  def syncModifications: Action[String] =
    MobileTokenAuth.jsonApiAction(parse.tolerantText(maxLength = maxModificationsPayloadBytes)) {
      implicit user => request =>
        parseJsonObject(request.body) match {
          case Left(errResult) => errResult
          case Right(json) =>
            (json \ "modifications").toOption match {
              case Some(JsArray(elems)) =>
                val parsedTry = Try(elems.map(JsonApiCodec.modificationFromJson).toVector)
                parsedTry match {
                  case Failure(e: ForbiddenEntityModificationException) =>
                    MobileTokenAuth.errorJsonResult(Forbidden, "forbidden", e.getMessage)
                  case Failure(e) =>
                    MobileTokenAuth.errorJsonResult(
                      BadRequest,
                      "bad_request",
                      Option(e.getMessage).getOrElse("Invalid modification payload"),
                    )
                  case Success(modifications) =>
                    val permissionCheck = Try {
                      for (modification <- modifications) {
                        entityPermissions.checkAllowedForWrite(modification)
                      }
                    }
                    permissionCheck match {
                      case Failure(e) =>
                        MobileTokenAuth.errorJsonResult(
                          Forbidden,
                          "forbidden",
                          Option(e.getMessage).getOrElse("Not allowed to apply modification"),
                        )
                      case Success(_) =>
                        val persistFuture = entityAccess.persistEntityModificationsAsync(modifications)
                        Await.result(persistFuture, ScalaDuration.Inf)
                        Ok(
                          Json.obj(
                            "appliedCount" -> modifications.size,
                            "nextUpdateToken" -> toUpdateToken(clock.nowInstant),
                          )
                        )
                    }
                }
              case _ =>
                MobileTokenAuth.errorJsonResult(
                  BadRequest,
                  "bad_request",
                  "Field 'modifications' (JSON array) is required",
                )
            }
        }
    }

  // **************** WebSocket push endpoint **************** //
  def pushWebsocket(updateToken: String): WebSocket = WebSocket.acceptOrResult[String, String] { request =>
    Future.successful {
      MobileTokenAuth.authenticateRequest(request) match {
        case None =>
          Left(MobileTokenAuth.unauthorizedJsonResult())
        case Some(user) =>
          implicit val implicitUser: User = user
          Right(buildPushFlow(updateToken))
      }
    }
  }

  // **************** Private helpers **************** //
  private def buildPushFlow(updateToken: String)(implicit user: User): Flow[String, String, _] = {
    Try(toInstant(updateToken)) match {
      case Failure(_) =>
        val errorFrame = Json.stringify(
          Json.obj("type" -> "full_sync_required", "reason" -> "malformed_update_token")
        )
        Flow.fromSinkAndSourceCoupled(Sink.ignore, Source.single(errorFrame))

      case Success(sinceInstant) if isTooOldForIncrementalSync(sinceInstant) =>
        val fullSyncFrame = Json.stringify(Json.obj("type" -> "full_sync_required"))
        Flow.fromSinkAndSourceCoupled(Sink.ignore, Source.single(fullSyncFrame))

      case Success(sinceInstant) =>
        // Subscribe BEFORE querying historical modifications so concurrent edits are buffered & replayed.
        val livePublisher: Publisher[EntityModificationsWithToken] =
          Publishers.delayMessagesUntilFirstSubscriber(
            Publishers.filter(
              Publishers.map[EntityModificationsWithToken, EntityModificationsWithToken](
                entityAccess.entityModificationPublisher,
                mappingFunction = packet =>
                  packet.copy(modifications = filterModificationsForMobileUser(packet.modifications)),
              ),
              filterFunction = _.modifications.nonEmpty,
            )
          )

        val (initialMods, initialNextToken) = queryModificationsSince(sinceInstant)
        val firstFrame = modificationsFrameToJson(initialMods, initialNextToken)

        val liveSource: Source[String, _] = Source.fromPublisher(
          Publishers.map(
            livePublisher,
            (packet: EntityModificationsWithToken) =>
              modificationsFrameToJson(packet.modifications, packet.nextUpdateToken),
          )
        )
        val heartbeatSource: Source[String, _] =
          Source.tick(5.seconds, 5.seconds, Json.stringify(Json.obj("type" -> "heartbeat")))

        val out: Source[String, _] =
          Source
            .single(firstFrame)
            .concat(Source.combine(liveSource, heartbeatSource)(Merge(_)))

        Flow.fromSinkAndSourceCoupled(Sink.ignore, out)
    }
  }

  private def queryModificationsSince(sinceInstant: Instant)(implicit
      user: User
  ): (Seq[EntityModification], String) = {
    val nextUpdateToken = toUpdateToken(clock.nowInstant)
    val modificationEntities = dbRun(
      entityAccess
        .newSlickQuery[EntityModificationEntity]()
        .filter(_.instant >= sinceInstant)
        .sortBy(m => (m.instant, m.instantNanos))
    )
    val allModifications = modificationEntities.toStream.map(_.modification).toVector
    (filterModificationsForMobileUser(allModifications), nextUpdateToken)
  }

  private def filterModificationsForMobileUser(
      modifications: Seq[EntityModification]
  )(implicit user: User): Seq[EntityModification] = {
    modifications.filter { mod =>
      mod.entityType match {
        case User.Type =>
          false
        case DocumentPermissionAndPlacement.Type =>
          mod match {
            case EntityModification.Add(e: DocumentPermissionAndPlacement) =>
              e.userId == user.id && entityPermissions.isAllowedToStream(mod)
            case EntityModification.Update(e: DocumentPermissionAndPlacement) =>
              e.userId == user.id && entityPermissions.isAllowedToStream(mod)
            case EntityModification.Remove(_) =>
              entityPermissions.isAllowedToStream(mod)
            case _ =>
              false
          }
        case _ =>
          entityPermissions.isAllowedToStream(mod)
      }
    }
  }

  private def isTooOldForIncrementalSync(sinceInstant: Instant): Boolean = {
    sinceInstant.isBefore(clock.nowInstant.minus(maxIncrementalSyncAge))
  }

  private def modificationsFrameToJson(
      modifications: Seq[EntityModification],
      nextUpdateToken: String,
  ): String = {
    Json.stringify(
      Json.obj(
        "type" -> "modifications",
        "modifications" -> JsArray(modifications.flatMap(JsonApiCodec.modificationToJson)),
        "nextUpdateToken" -> nextUpdateToken,
      )
    )
  }

  private def tokenResponseJson(issued: MobileTokenAuth.IssuedToken, user: User): JsObject = {
    Json.obj(
      "token" -> issued.token,
      "expiresAtEpochSec" -> issued.expiresAtEpochSec,
      "user" -> JsonApiCodec.userToJson(user),
      "serverVersion" -> AppVersion.versionString,
      "apiVersion" -> apiVersion,
    )
  }

  private def okJson(json: JsValue)(implicit request: RequestHeader): Result = {
    val jsonBytes = Json.stringify(json).getBytes(StandardCharsets.UTF_8)
    if (jsonBytes.length >= gzipMinBytes && acceptsGzip(request)) {
      val baos = new ByteArrayOutputStream()
      val gzipOut = new GZIPOutputStream(baos)
      try {
        gzipOut.write(jsonBytes)
      } finally {
        gzipOut.close()
      }
      Ok(ByteString.fromArray(baos.toByteArray))
        .as("application/json; charset=utf-8")
        .withHeaders(CONTENT_ENCODING -> "gzip", VARY -> ACCEPT_ENCODING)
    } else {
      Ok(json).withHeaders(VARY -> ACCEPT_ENCODING)
    }
  }

  private def acceptsGzip(request: RequestHeader): Boolean = {
    request.headers
      .get(ACCEPT_ENCODING)
      .exists { header =>
        header
          .split(",")
          .map(_.trim.toLowerCase(Locale.ROOT))
          .exists { entry =>
            val parts = entry.split(";").map(_.trim)
            val isGzip = parts.headOption.contains("gzip")
            val explicitlyDisabled = parts.drop(1).exists { param =>
              param.startsWith("q=") && Try(param.drop(2).toDouble).toOption.contains(0.0)
            }
            isGzip && !explicitlyDisabled
          }
      }
  }

  private def parseJsonObject(body: String): Either[Result, JsObject] = {
    Try(Json.parse(body)) match {
      case Success(obj: JsObject) => Right(obj)
      case _ =>
        Left(
          MobileTokenAuth.errorJsonResult(
            BadRequest,
            "bad_request",
            "Request body must be a valid JSON object",
          )
        )
    }
  }

  private def maybeSendLoginFailedEmail(loginName: Option[String], password: Option[String]): Unit = {
    val enabled =
      playConfiguration.getOptional[Boolean]("app.mailer.onFailedLoginAttempt.enable").getOrElse(false)
    if (enabled) {
      val email = Email(
        subject = playConfiguration.get[String]("app.mailer.onFailedLoginAttempt.subject"),
        from = playConfiguration.get[String]("app.mailer.onFailedLoginAttempt.from"),
        to = Seq(playConfiguration.get[String]("app.mailer.onFailedLoginAttempt.to")),
        bodyText = Some(
          "Failed login attempt (JSON API):\n" +
            s"- login name: '${loginName.getOrElse("")}'\n" +
            s"- password: ${password.getOrElse("").length} characters"
        ),
      )
      mailerClient.send(email)
    }
  }
}
