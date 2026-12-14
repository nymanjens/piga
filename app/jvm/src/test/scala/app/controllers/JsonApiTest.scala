package app.controllers

import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import java.time.Duration
import java.time.Instant
import java.time.Month
import java.util.zip.GZIPInputStream

import akka.stream.scaladsl.Sink
import akka.stream.scaladsl.Source
import app.api.AppEntityPermissions
import app.common.testing._
import app.controllers.helpers.JsonApiCodec
import app.controllers.helpers.MobileTokenAuth
import app.models.access.JvmEntityAccess
import app.models.access.ModelFields
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import app.models.document.TaskEntity
import app.models.user.User
import app.models.user.Users
import com.google.inject._
import hydro.common.OrderToken
import hydro.common.UpdateTokens.toUpdateToken
import hydro.common.testing._
import hydro.common.time.LocalDateTimes
import hydro.controllers.helpers.AuthenticatedAction
import hydro.models.UpdatableEntity.LastUpdateTime
import hydro.models.modification.EntityModification
import org.junit.runner._
import org.specs2.runner._
import play.api.Configuration
import play.api.http.websocket.TextMessage
import play.api.libs.json._
import play.api.libs.mailer.Email
import play.api.libs.mailer.MailerClient
import play.api.mvc.ControllerComponents
import play.api.test._
import play.api.test.Helpers._

import scala.collection.immutable.Seq
import scala.collection.mutable

@RunWith(classOf[JUnitRunner])
class JsonApiTest extends HookedSpecification {

  @Inject implicit private val entityAccess: JvmEntityAccess = null
  @Inject implicit private val clock: FakeClock = null

  private val baseInstant = Instant.ofEpochSecond(1700000000L)
  private val testSecret = "super-secret-key-for-json-api-tests"
  private val sentEmails: mutable.Buffer[Email] = mutable.Buffer()

  implicit private var playConfiguration: Configuration = _

  override def before() = {
    Guice.createInjector(new TestModule).injectMembers(this)
    clock.setNowInstant(baseInstant)
    sentEmails.clear()
    playConfiguration = Configuration.from(
      Map(
        "play.http.secret.key" -> testSecret,
        "app.mailer.onFailedLoginAttempt.enable" -> true,
        "app.mailer.onFailedLoginAttempt.subject" -> "Failed login",
        "app.mailer.onFailedLoginAttempt.from" -> "from@example.com",
        "app.mailer.onFailedLoginAttempt.to" -> "to@example.com",
      )
    )
  }

  private def createController(cc: ControllerComponents): JsonApi = {
    val stubMailerClient = new MailerClient {
      override def send(data: Email): String = {
        sentEmails += data
        "sent"
      }
    }
    val permissions = new AppEntityPermissions()(entityAccess)
    new JsonApi()(
      messagesApi = cc.messagesApi,
      components = cc,
      clock = clock,
      entityAccess = entityAccess,
      entityPermissions = permissions,
      playConfiguration = playConfiguration,
      mailerClient = stubMailerClient,
    )
  }

  private def persistUser(loginName: String, password: String, name: String): User = {
    TestUtils.persist(Users.createUser(loginName = loginName, password = password, name = name))
  }

  private def persistDocForUser(
      docName: String,
      owner: User,
      orderToken: OrderToken = OrderToken.middle,
  ): (DocumentEntity, DocumentPermissionAndPlacement) = {
    val doc = TestUtils.persist(DocumentEntity(name = docName))
    val perm = TestUtils.persist(
      DocumentPermissionAndPlacement(
        documentId = doc.id,
        userId = owner.id,
        orderToken = orderToken,
      )
    )
    (doc, perm)
  }

  "POST /api/v1/auth/login" should {
    "issue token for valid credentials and never leak passwordHash" in new WithApplication {
      implicit val mat = app.materializer
      val cc = Helpers.stubControllerComponents()
      val controller = createController(cc)
      val alice = persistUser("alice", "correct-pw", "Alice")

      val req = FakeRequest(POST, "/api/v1/auth/login")
        .withBody(Json.stringify(Json.obj("loginName" -> "alice", "password" -> "correct-pw")))
      val res = Helpers.await(call(controller.login, req))

      res.header.status mustEqual OK
      val json = Json.parse(contentAsString(scala.concurrent.Future.successful(res)))
      val token = (json \ "token").as[String]
      token must startWith("v1.")
      (json \ "expiresAtEpochSec").as[Long] mustEqual
        (baseInstant.getEpochSecond + MobileTokenAuth.tokenValidityDuration.getSeconds)
      (json \ "user" \ "id").as[Long] mustEqual alice.id
      (json \ "user" \ "loginName").as[String] mustEqual "alice"
      (json \ "user" \ "name").as[String] mustEqual "Alice"
      (json \ "user" \ "passwordHash").toOption mustEqual None
      (json \ "apiVersion").as[Int] mustEqual 1
      sentEmails.isEmpty mustEqual true
    }

    "return 401 JSON with source=piga and send failed login email on invalid password" in new WithApplication {
      implicit val mat = app.materializer
      val cc = Helpers.stubControllerComponents()
      val controller = createController(cc)
      persistUser("alice", "correct-pw", "Alice")

      val req = FakeRequest(POST, "/api/v1/auth/login")
        .withBody(Json.stringify(Json.obj("loginName" -> "alice", "password" -> "wrong-pw")))
      val res = Helpers.await(call(controller.login, req))

      res.header.status mustEqual UNAUTHORIZED
      val json = Json.parse(contentAsString(scala.concurrent.Future.successful(res)))
      (json \ "source").as[String] mustEqual "piga"
      (json \ "error").as[String] mustEqual "invalid_credentials"
      sentEmails.size mustEqual 1
    }

    "return 400 JSON on malformed body" in new WithApplication {
      implicit val mat = app.materializer
      val cc = Helpers.stubControllerComponents()
      val controller = createController(cc)

      val req = FakeRequest(POST, "/api/v1/auth/login").withBody("not json")
      val res = Helpers.await(call(controller.login, req))

      res.header.status mustEqual BAD_REQUEST
      val json = Json.parse(contentAsString(scala.concurrent.Future.successful(res)))
      (json \ "source").as[String] mustEqual "piga"
      (json \ "error").as[String] mustEqual "bad_request"
    }
  }

  "X-Piga-Token auth, refresh, and /api/v1/auth/me" should {
    "authenticate via X-Piga-Token, reject tampered/expired tokens, and invalidate on password change" in
      new WithApplication {
        implicit val mat = app.materializer
        val cc = Helpers.stubControllerComponents()
        val controller = createController(cc)
        val alice = persistUser("alice", "pw1", "Alice")

        val issued = MobileTokenAuth.issueToken(alice)

        // Valid token works
        val okRes = Helpers.await(
          call(controller.me, FakeRequest(GET, "/api/v1/auth/me").withHeaders("X-Piga-Token" -> issued.token))
        )
        okRes.header.status mustEqual OK
        val okJson = Json.parse(contentAsString(scala.concurrent.Future.successful(okRes)))
        (okJson \ "user" \ "loginName").as[String] mustEqual "alice"

        // Missing auth returns 401 JSON (never 302 redirect)
        val unauthRes = Helpers.await(call(controller.me, FakeRequest(GET, "/api/v1/auth/me")))
        unauthRes.header.status mustEqual UNAUTHORIZED
        val unauthJson = Json.parse(contentAsString(scala.concurrent.Future.successful(unauthRes)))
        (unauthJson \ "source").as[String] mustEqual "piga"
        (unauthJson \ "error").as[String] mustEqual "unauthorized"

        // Tampered signature rejected
        val tampered = issued.token.dropRight(2) + "AA"
        val tamperedRes = Helpers.await(
          call(controller.me, FakeRequest(GET, "/api/v1/auth/me").withHeaders("X-Piga-Token" -> tampered))
        )
        tamperedRes.header.status mustEqual UNAUTHORIZED

        // Invalid X-Piga-Token does NOT silently fall back to PLAY_SESSION cookie
        val session = AuthenticatedAction.createSession("alice")
        val strictRes = Helpers.await(
          call(
            controller.me,
            FakeRequest(GET, "/api/v1/auth/me")
              .withHeaders("X-Piga-Token" -> tampered)
              .withSession(session.data.toSeq: _*),
          )
        )
        strictRes.header.status mustEqual UNAUTHORIZED

        // Fallback PLAY_SESSION works when X-Piga-Token is omitted
        val cookieRes = Helpers.await(
          call(controller.me, FakeRequest(GET, "/api/v1/auth/me").withSession(session.data.toSeq: _*))
        )
        cookieRes.header.status mustEqual OK

        // Sliding refresh extends expiry
        clock.setNowInstant(baseInstant.plus(Duration.ofDays(100)))
        val refreshRes = Helpers.await(
          call(
            controller.refresh,
            FakeRequest(POST, "/api/v1/auth/refresh").withHeaders("X-Piga-Token" -> issued.token),
          )
        )
        refreshRes.header.status mustEqual OK
        val refreshJson = Json.parse(contentAsString(scala.concurrent.Future.successful(refreshRes)))
        val refreshedToken = (refreshJson \ "token").as[String]
        (refreshJson \ "expiresAtEpochSec").as[Long] must beGreaterThan(issued.expiresAtEpochSec)

        // Expired token rejected
        clock.setNowInstant(baseInstant.plus(Duration.ofDays(181)))
        val expiredOldRes = Helpers.await(
          call(controller.me, FakeRequest(GET, "/api/v1/auth/me").withHeaders("X-Piga-Token" -> issued.token))
        )
        expiredOldRes.header.status mustEqual UNAUTHORIZED
        // Refreshed token still valid
        val validRefreshedRes = Helpers.await(
          call(
            controller.me,
            FakeRequest(GET, "/api/v1/auth/me").withHeaders("X-Piga-Token" -> refreshedToken),
          )
        )
        validRefreshedRes.header.status mustEqual OK

        // Password change immediately invalidates refreshed token
        val updatedAlice = Users.copyUserWithPassword(alice, "pw2")
        entityAccess.persistEntityModifications(
          EntityModification.createUpdateAllFields(updatedAlice)
        )(alice)
        val afterPwChangeRes = Helpers.await(
          call(
            controller.me,
            FakeRequest(GET, "/api/v1/auth/me").withHeaders("X-Piga-Token" -> refreshedToken),
          )
        )
        afterPwChangeRes.header.status mustEqual UNAUTHORIZED
      }
  }

  "GET /api/v1/sync/full" should {
    "return only entities authorized for the authenticated user" in new WithApplication {
      implicit val mat = app.materializer
      val cc = Helpers.stubControllerComponents()
      val controller = createController(cc)
      val alice = persistUser("alice", "pw", "Alice")
      val bob = persistUser("bob", "pw", "Bob")

      val (aliceDoc, alicePerm) = persistDocForUser("Alice Doc", alice, OrderToken(List(-10)))
      val (bobDoc, _) = persistDocForUser("Bob Secret Doc", bob, OrderToken(List(10)))

      val aliceTask = TestUtils.persist(
        TaskEntity(
          documentId = aliceDoc.id,
          contentHtml = "Buy <b>milk</b>",
          orderToken = OrderToken.middle,
          indentation = 1,
          collapsed = false,
          checked = false,
          delayedUntil = Some(LocalDateTimes.createDateTime(2026, Month.DECEMBER, 20)),
          tags = Seq("groceries", "#boodschappenlijstje"),
          lastContentModifierUserId = alice.id,
        )
      )
      TestUtils.persist(
        TaskEntity(
          documentId = bobDoc.id,
          contentHtml = "Bob private task",
          orderToken = OrderToken.middle,
          indentation = 0,
          collapsed = false,
          checked = false,
          delayedUntil = None,
          tags = Seq(),
          lastContentModifierUserId = bob.id,
        )
      )

      val token = MobileTokenAuth.issueToken(alice).token
      val res = Helpers.await(
        call(controller.syncFull, FakeRequest(GET, "/api/v1/sync/full").withHeaders("X-Piga-Token" -> token))
      )
      res.header.status mustEqual OK
      val json = Json.parse(contentAsString(scala.concurrent.Future.successful(res)))

      (json \ "nextUpdateToken").as[String] mustEqual toUpdateToken(baseInstant)
      (json \ "documents").as[JsArray].value.map(d => (d \ "id").as[Long]) mustEqual Seq(aliceDoc.id)
      (json \ "documentPermissions").as[JsArray].value.map(p => (p \ "id").as[Long]) mustEqual Seq(
        alicePerm.id
      )
      val tasks = (json \ "tasks").as[JsArray].value
      tasks.size mustEqual 1
      (tasks.head \ "id").as[Long] mustEqual aliceTask.id
      (tasks.head \ "contentHtml").as[String] mustEqual "Buy <b>milk</b>"
      (tasks.head \ "orderToken").as[Seq[Int]] mustEqual Seq(0)
      (tasks.head \ "delayedUntil").as[String] mustEqual "2026-12-20T00:00:00"
      (tasks.head \ "tags").as[Seq[String]] mustEqual Seq("groceries", "#boodschappenlijstje")

      // Gzip compression when Accept-Encoding: gzip is sent and payload >= 512 bytes
      val gzipRes = Helpers.await(
        call(
          controller.syncFull,
          FakeRequest(GET, "/api/v1/sync/full")
            .withHeaders("X-Piga-Token" -> token, ACCEPT_ENCODING -> "gzip, deflate"),
        )
      )
      gzipRes.header.status mustEqual OK
      gzipRes.header.headers.get(CONTENT_ENCODING) mustEqual Some("gzip")
      val compressedBytes = contentAsBytes(scala.concurrent.Future.successful(gzipRes)).toArray
      val gzipIn = new GZIPInputStream(new ByteArrayInputStream(compressedBytes))
      val out = new ByteArrayOutputStream()
      val buf = new Array[Byte](1024)
      var n = gzipIn.read(buf)
      while (n != -1) {
        out.write(buf, 0, n)
        n = gzipIn.read(buf)
      }
      gzipIn.close()
      val decompressedJson = Json.parse(new String(out.toByteArray, StandardCharsets.UTF_8))
      decompressedJson mustEqual json
    }
  }

  "GET /api/v1/sync/changes" should {
    "return incremental filtered changes, skip User mods, and flag fullSyncRequired for old tokens" in
      new WithApplication {
        implicit val mat = app.materializer
        val cc = Helpers.stubControllerComponents()
        val controller = createController(cc)
        val alice = persistUser("alice", "pw", "Alice")
        val bob = persistUser("bob", "pw", "Bob")
        val (aliceDoc, _) = persistDocForUser("Alice Doc", alice)
        val (bobDoc, _) = persistDocForUser("Bob Doc", bob)

        val sinceToken = toUpdateToken(baseInstant.plusSeconds(10))

        // Persist changes after sinceToken: one Alice task, one Bob task, one User update
        clock.setNowInstant(baseInstant.plusSeconds(20))
        val newAliceTask = TestUtils.persist(
          TaskEntity(
            documentId = aliceDoc.id,
            contentHtml = "After token",
            orderToken = OrderToken.middle,
            indentation = 0,
            collapsed = false,
            checked = false,
            delayedUntil = None,
            tags = Seq(),
            lastContentModifierUserId = alice.id,
          )
        )
        TestUtils.persist(
          TaskEntity(
            documentId = bobDoc.id,
            contentHtml = "Bob hidden",
            orderToken = OrderToken.middle,
            indentation = 0,
            collapsed = false,
            checked = false,
            delayedUntil = None,
            tags = Seq(),
            lastContentModifierUserId = bob.id,
          )
        )
        entityAccess.persistEntityModifications(
          EntityModification.createUpdateAllFields(bob.copy(name = "Bobby"))
        )(bob)

        val token = MobileTokenAuth.issueToken(alice).token

        // Missing since -> 400
        val missingRes = Helpers.await(
          call(
            controller.syncChanges(None),
            FakeRequest(GET, "/api/v1/sync/changes").withHeaders("X-Piga-Token" -> token),
          )
        )
        missingRes.header.status mustEqual BAD_REQUEST

        // Normal delta sync -> only Alice's task modification returned
        val deltaRes = Helpers.await(
          call(
            controller.syncChanges(Some(sinceToken)),
            FakeRequest(GET, s"/api/v1/sync/changes?since=$sinceToken").withHeaders("X-Piga-Token" -> token),
          )
        )
        deltaRes.header.status mustEqual OK
        val deltaJson = Json.parse(contentAsString(scala.concurrent.Future.successful(deltaRes)))
        (deltaJson \ "fullSyncRequired").as[Boolean] mustEqual false
        val mods = (deltaJson \ "modifications").as[JsArray].value
        mods.size mustEqual 1
        (mods.head \ "op").as[String] mustEqual "add"
        (mods.head \ "entityType").as[String] mustEqual "TaskEntity"
        (mods.head \ "entityId").as[Long] mustEqual newAliceTask.id

        // Old token (>150 days) -> fullSyncRequired = true
        clock.setNowInstant(baseInstant.plus(Duration.ofDays(160)))
        val oldRes = Helpers.await(
          call(
            controller.syncChanges(Some(sinceToken)),
            FakeRequest(GET, s"/api/v1/sync/changes?since=$sinceToken").withHeaders("X-Piga-Token" -> token),
          )
        )
        oldRes.header.status mustEqual OK
        val oldJson = Json.parse(contentAsString(scala.concurrent.Future.successful(oldRes)))
        (oldJson \ "fullSyncRequired").as[Boolean] mustEqual true
        (oldJson \ "modifications").as[JsArray].value.isEmpty mustEqual true
      }
  }

  "POST /api/v1/sync/modifications" should {
    "persist add, LWW field update, idempotent retry, remove, and enforce document permissions" in
      new WithApplication {
        implicit val mat = app.materializer
        val cc = Helpers.stubControllerComponents()
        val controller = createController(cc)
        val alice = persistUser("alice", "pw", "Alice")
        val bob = persistUser("bob", "pw", "Bob")
        val (aliceDoc, _) = persistDocForUser("Alice Doc", alice)
        val (bobDoc, _) = persistDocForUser("Bob Doc", bob)
        val token = MobileTokenAuth.issueToken(alice).token

        val taskId = 555123456789L
        val addedTask = TaskEntity(
          documentId = aliceDoc.id,
          contentHtml = "Initial text",
          orderToken = OrderToken(List(-100, 50)),
          indentation = 1,
          collapsed = false,
          checked = false,
          delayedUntil = None,
          tags = Seq("work"),
          lastContentModifierUserId = alice.id,
          idOption = Some(taskId),
        )
        val addBody = Json.stringify(
          Json.obj(
            "modifications" -> Json.arr(
              JsonApiCodec.modificationToJson(EntityModification.Add(addedTask)).get
            )
          )
        )

        // 1. Add task
        val addRes = Helpers.await(
          call(
            controller.syncModifications,
            FakeRequest(POST, "/api/v1/sync/modifications")
              .withHeaders("X-Piga-Token" -> token)
              .withBody(addBody),
          )
        )
        addRes.header.status mustEqual OK
        entityAccess.newQuerySync[TaskEntity]().findById(taskId).contentHtml mustEqual "Initial text"

        // 2. Idempotent retry of same Add succeeds without duplicating
        val retryRes = Helpers.await(
          call(
            controller.syncModifications,
            FakeRequest(POST, "/api/v1/sync/modifications")
              .withHeaders("X-Piga-Token" -> token)
              .withBody(addBody),
          )
        )
        retryRes.header.status mustEqual OK
        entityAccess.newQuerySync[TaskEntity]().data().count(_.id == taskId) mustEqual 1

        // 3. Field-level LWW merge: server updates contentHtml at T+10s, mobile updates checked+collapsed at T+5s
        val serverUpdateTime = baseInstant.plusSeconds(10)
        clock.setNowInstant(serverUpdateTime)
        val serverUpdated = addedTask.copy(contentHtml = "Desktop edited text")
        entityAccess.persistEntityModifications(
          EntityModification.createUpdate(serverUpdated, Seq(ModelFields.TaskEntity.contentHtml))
        )(alice)

        val mobileUpdateTime = baseInstant.plusSeconds(5)
        val mobileUpdated = addedTask.copy(
          checked = true,
          collapsed = true,
          lastUpdateTime = LastUpdateTime.someFieldsUpdated(
            Seq(ModelFields.TaskEntity.checked, ModelFields.TaskEntity.collapsed),
            mobileUpdateTime,
          ),
        )
        val updateBody = Json.stringify(
          Json.obj(
            "modifications" -> Json.arr(
              JsonApiCodec.modificationToJson(EntityModification.Update(mobileUpdated)).get
            )
          )
        )
        val updateRes = Helpers.await(
          call(
            controller.syncModifications,
            FakeRequest(POST, "/api/v1/sync/modifications")
              .withHeaders("X-Piga-Token" -> token)
              .withBody(updateBody),
          )
        )
        updateRes.header.status mustEqual OK
        val merged = entityAccess.newQuerySync[TaskEntity]().findById(taskId)
        merged.contentHtml mustEqual "Desktop edited text"
        merged.checked mustEqual true
        merged.collapsed mustEqual true

        // 4. Remove task
        val removeBody = Json.stringify(
          Json.obj(
            "modifications" -> Json.arr(
              Json.obj("op" -> "remove", "entityType" -> "TaskEntity", "entityId" -> taskId)
            )
          )
        )
        val removeRes = Helpers.await(
          call(
            controller.syncModifications,
            FakeRequest(POST, "/api/v1/sync/modifications")
              .withHeaders("X-Piga-Token" -> token)
              .withBody(removeBody),
          )
        )
        removeRes.header.status mustEqual OK
        entityAccess.newQuerySync[TaskEntity]().data().exists(_.id == taskId) mustEqual false

        // 5. Forbidden write to Bob's document -> 403
        val bobTask = addedTask.copy(idOption = Some(999999L), documentId = bobDoc.id)
        val forbiddenBody = Json.stringify(
          Json.obj(
            "modifications" -> Json.arr(JsonApiCodec.modificationToJson(EntityModification.Add(bobTask)).get)
          )
        )
        val forbiddenRes = Helpers.await(
          call(
            controller.syncModifications,
            FakeRequest(POST, "/api/v1/sync/modifications")
              .withHeaders("X-Piga-Token" -> token)
              .withBody(forbiddenBody),
          )
        )
        forbiddenRes.header.status mustEqual FORBIDDEN
        val forbiddenJson = Json.parse(contentAsString(scala.concurrent.Future.successful(forbiddenRes)))
        (forbiddenJson \ "source").as[String] mustEqual "piga"
        (forbiddenJson \ "error").as[String] mustEqual "forbidden"

        // 6. Forbidden write to User entity -> 403
        val userModBody = Json.stringify(
          Json.obj(
            "modifications" -> Json.arr(
              Json.obj("op" -> "remove", "entityType" -> "User", "entityId" -> bob.id)
            )
          )
        )
        val userForbiddenRes = Helpers.await(
          call(
            controller.syncModifications,
            FakeRequest(POST, "/api/v1/sync/modifications")
              .withHeaders("X-Piga-Token" -> token)
              .withBody(userModBody),
          )
        )
        userForbiddenRes.header.status mustEqual FORBIDDEN
      }
  }

  "GET /api/v1/ws/push/:updateToken/" should {
    "return 401 JSON when unauthenticated, and stream initial + live modifications when authenticated" in
      new WithApplication {
        implicit val mat = app.materializer
        val cc = Helpers.stubControllerComponents()
        val controller = createController(cc)
        val alice = persistUser("alice", "pw", "Alice")
        val (aliceDoc, _) = persistDocForUser("Alice Doc", alice)
        val token = MobileTokenAuth.issueToken(alice).token
        val sinceToken = toUpdateToken(baseInstant)

        // Unauthenticated upgrade returns Left(401 JSON)
        val unauthWs = Helpers.await(
          controller.pushWebsocket(sinceToken)(FakeRequest(GET, s"/api/v1/ws/push/$sinceToken/"))
        )
        unauthWs must beLeft
        unauthWs.left.get.header.status mustEqual UNAUTHORIZED

        // Authenticated upgrade streams initial frame then live push frame
        val authWs = Helpers.await(
          controller.pushWebsocket(sinceToken)(
            FakeRequest(GET, s"/api/v1/ws/push/$sinceToken/").withHeaders("X-Piga-Token" -> token)
          )
        )
        authWs must beRight
        val flow = authWs.right.get

        val firstTwoFuture = Source
          .maybe[play.api.http.websocket.Message]
          .via(flow)
          .collect { case TextMessage(text) => Json.parse(text) }
          .filter(j => (j \ "type").as[String] == "modifications")
          .take(2)
          .runWith(Sink.seq)

        // Trigger a live modification after connecting
        clock.setNowInstant(baseInstant.plusSeconds(30))
        val liveTask = TestUtils.persist(
          TaskEntity(
            documentId = aliceDoc.id,
            contentHtml = "Live pushed task",
            orderToken = OrderToken.middle,
            indentation = 0,
            collapsed = false,
            checked = false,
            delayedUntil = None,
            tags = Seq(),
            lastContentModifierUserId = alice.id,
          )
        )

        val frames = Helpers.await(firstTwoFuture)
        frames.size mustEqual 2
        val liveMods = (frames(1) \ "modifications").as[JsArray].value
        liveMods.exists(m => (m \ "entityId").as[Long] == liveTask.id) mustEqual true

        // Old token produces full_sync_required frame
        clock.setNowInstant(baseInstant.plus(Duration.ofDays(160)))
        val oldWs = Helpers.await(
          controller.pushWebsocket(sinceToken)(
            FakeRequest(GET, s"/api/v1/ws/push/$sinceToken/").withHeaders("X-Piga-Token" -> token)
          )
        )
        oldWs must beRight
        val oldFrames = Helpers.await(
          Source
            .empty[play.api.http.websocket.Message]
            .via(oldWs.right.get)
            .collect { case TextMessage(text) => Json.parse(text) }
            .runWith(Sink.seq)
        )
        oldFrames.size mustEqual 1
        (oldFrames.head \ "type").as[String] mustEqual "full_sync_required"
      }
  }
}
