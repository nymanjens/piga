package app.controllers

import java.time.Instant
import java.time.Month

import app.common.testing._
import app.models.access.JvmEntityAccess
import app.models.access.ModelFields
import app.models.document.DocumentEntity
import app.models.document.TaskEntity
import com.google.inject._
import hydro.common.OrderToken
import hydro.common.testing._
import hydro.common.time.LocalDateTime
import hydro.common.time.LocalDateTimes
import hydro.models.access.DbQueryImplicits._
import org.junit.runner._
import org.specs2.runner._
import play.api.Configuration
import play.api.Environment
import play.api.libs.json.Json
import play.api.mvc.ControllerComponents
import play.api.test._
import play.api.test.Helpers._

import scala.collection.immutable.Seq
import scala.concurrent.Future

@RunWith(classOf[JUnitRunner])
class ExternalApiTest extends HookedSpecification {

  @Inject implicit private val entityAccess: JvmEntityAccess = null
  @Inject implicit private val clock: FakeClock = null

  private val testSecret = "super-secret-key-for-external-api-tests"
  private val todayInstant = Instant.parse("2026-12-22T10:00:00Z")
  private val date2026_12_22 = LocalDateTimes.createDateTime(2026, Month.DECEMBER, 22)
  private val date2027_01_10 = LocalDateTimes.createDateTime(2027, Month.JANUARY, 10)
  private val date2027_02_15 = LocalDateTimes.createDateTime(2027, Month.FEBRUARY, 15)

  implicit private var playConfiguration: Configuration = _

  override def before() = {
    Guice.createInjector(new TestModule).injectMembers(this)
    clock.setNow(date2026_12_22)
    clock.setNowInstant(todayInstant)
    playConfiguration = Configuration.from(
      Map(
        "play.http.secret.key" -> testSecret
      )
    )
  }

  private def createController(cc: ControllerComponents, env: Environment): ExternalApi = {
    new ExternalApi()(
      messagesApi = cc.messagesApi,
      components = cc,
      entityAccess = entityAccess,
      playConfiguration = playConfiguration,
      env = env,
      clock = clock,
    )
  }

  private case class TaskSpec(
      html: String,
      indent: Int,
      delayedUntil: Option[LocalDateTime] = None,
      tags: Seq[String] = Seq(),
      collapsed: Boolean = false,
      checked: Boolean = false,
  )

  private def persistTaskSpecs(docName: String, specs: Seq[TaskSpec]): DocumentEntity = {
    val doc = TestUtils.persist(DocumentEntity(name = docName))
    if (specs.nonEmpty) {
      val tokens = OrderToken.evenlyDistributedValuesBetween(specs.size, None, None)
      for ((spec, token) <- specs zip tokens) {
        TestUtils.persist(
          TaskEntity(
            documentId = doc.id,
            contentHtml = spec.html,
            orderToken = token,
            indentation = spec.indent,
            collapsed = spec.collapsed,
            checked = spec.checked,
            delayedUntil = spec.delayedUntil,
            tags = spec.tags,
            lastContentModifierUserId = 1L,
          )
        )
      }
    }
    doc
  }

  private def persistTasks(
      docName: String,
      specs: Seq[(String, Int, Option[LocalDateTime], Seq[String])],
  ): DocumentEntity = {
    persistTaskSpecs(
      docName,
      specs.map { case (html, indent, delayedUntil, tags) =>
        TaskSpec(html = html, indent = indent, delayedUntil = delayedUntil, tags = tags)
      },
    )
  }

  "GET /externalapi/processdelayedtasks/:secret/" should {
    "move due tasks and their children to #todo_unsorted and return OK" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTasks(
        "TODO",
        Seq(
          ("Delayed", 1, None, Seq("#delayed_tasks")),
          ("Future task", 2, Some(date2027_01_10), Seq()),
          ("Due task", 2, Some(date2026_12_22), Seq()),
          ("Due child", 3, None, Seq()),
          ("Unsorted", 1, None, Seq("#todo_unsorted")),
          ("Existing unsorted", 2, None, Seq()),
        ),
      )

      val res = Helpers.await(
        call(
          controller.processDelayedTasks(testSecret),
          FakeRequest(GET, s"/externalapi/processdelayedtasks/$testSecret/"),
        )
      )

      res.header.status mustEqual OK
      val body = contentAsString(Future.successful(res))
      body must startWith("OK\n")
      body must contain("Moved 2 tasks (including children).")

      val tasks = entityAccess
        .newQuerySync[TaskEntity]()
        .filter(ModelFields.TaskEntity.documentId === doc.id)
        .data()
        .sorted
      tasks.map(t => (t.contentHtml, t.indentation, t.delayedUntil)) mustEqual Seq(
        ("Delayed", 1, None),
        ("Future task", 2, Some(date2027_01_10)),
        ("Unsorted", 1, None),
        ("Existing unsorted", 2, None),
        ("Due task", 2, None),
        ("Due child", 3, None),
      )
    }

    "return 400 text/plain with document details and truncated task list when direct children under #delayed_tasks lack dates" in
      new WithApplication {
        implicit val mat = app.materializer
        val controller = createController(Helpers.stubControllerComponents(), app.environment)
        val doc = persistTasks(
          "TODO",
          Seq(
            ("Delayed", 2, None, Seq("#delayed_tasks")),
            ("<b>First</b> &amp; task", 3, None, Seq()),
            ("Second task", 3, None, Seq()),
            ("Third task", 3, None, Seq()),
            ("Fourth task", 3, None, Seq()),
            ("Fifth task", 3, None, Seq()),
            ("Sixth task", 3, None, Seq()),
            ("Seventh task", 3, None, Seq()),
            ("Still dated", 3, Some(date2026_12_22), Seq()),
            ("Unsorted", 1, None, Seq("#todo_unsorted")),
          ),
        )

        val res = Helpers.await(
          call(
            controller.processDelayedTasks(testSecret),
            FakeRequest(GET, s"/externalapi/processdelayedtasks/$testSecret/"),
          )
        )

        res.header.status mustEqual BAD_REQUEST
        contentType(Future.successful(res)) mustEqual Some("text/plain")
        val body = contentAsString(Future.successful(res))
        body must contain(s"Invalid delayed tasks in document 'TODO' (id=${doc.id}):")
        body must contain("Found 7 direct child task(s) under #delayed_tasks missing a 'Delayed until' date:")
        body must contain("- 'First & task'")
        body must contain("- 'Fifth task'")
        body must not(contain("Sixth task"))
        body must contain("- ... and 2 more")
      }

    "return 400 text/plain when a delayed task is outside #delayed_tasks" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTasks(
        "TODO",
        Seq(
          ("Delayed", 1, None, Seq("#delayed_tasks")),
          ("Unsorted", 1, None, Seq("#todo_unsorted")),
          ("Stray delayed", 2, Some(date2027_01_10), Seq()),
        ),
      )

      val res = Helpers.await(
        call(
          controller.processDelayedTasks(testSecret),
          FakeRequest(GET, s"/externalapi/processdelayedtasks/$testSecret/"),
        )
      )

      res.header.status mustEqual BAD_REQUEST
      contentType(Future.successful(res)) mustEqual Some("text/plain")
      val body = contentAsString(Future.successful(res))
      body must contain(s"Invalid delayed tasks in document 'TODO' (id=${doc.id}):")
      body must contain("Found 1 task(s) with a 'Delayed until' date outside #delayed_tasks:")
      body must contain("- 'Stray delayed' (2027-01-10)")
    }

    "return 400 text/plain when a delayed task is nested too deeply under #delayed_tasks" in
      new WithApplication {
        implicit val mat = app.materializer
        val controller = createController(Helpers.stubControllerComponents(), app.environment)
        val doc = persistTasks(
          "TODO",
          Seq(
            ("Delayed", 1, None, Seq("#delayed_tasks")),
            ("Parent delayed", 2, Some(date2027_01_10), Seq()),
            ("Nested delayed", 3, Some(date2027_02_15), Seq()),
            ("Unsorted", 1, None, Seq("#todo_unsorted")),
          ),
        )

        val res = Helpers.await(
          call(
            controller.processDelayedTasks(testSecret),
            FakeRequest(GET, s"/externalapi/processdelayedtasks/$testSecret/"),
          )
        )

        res.header.status mustEqual BAD_REQUEST
        val body = contentAsString(Future.successful(res))
        body must contain(s"Invalid delayed tasks in document 'TODO' (id=${doc.id}):")
        body must contain(
          "Found 1 task(s) with a 'Delayed until' date nested too deeply under #delayed_tasks (expected indentation 2):"
        )
        body must contain("- 'Nested delayed' (2027-02-15)")
      }

    "return 400 text/plain when required tags are missing" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTasks(
        "Notes",
        Seq(
          ("Orphan delayed", 1, Some(date2027_01_10), Seq())
        ),
      )

      val res = Helpers.await(
        call(
          controller.processDelayedTasks(testSecret),
          FakeRequest(GET, s"/externalapi/processdelayedtasks/$testSecret/"),
        )
      )

      res.header.status mustEqual BAD_REQUEST
      val body = contentAsString(Future.successful(res))
      body must contain(s"Invalid delayed tasks in document 'Notes' (id=${doc.id}):")
      body must contain(
        "Document contains delayed tasks but is missing required tag(s): #todo_unsorted, #delayed_tasks."
      )
    }

    "return 400 text/plain naming out-of-order pairs when delayed tasks are unsorted" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTasks(
        "TODO",
        Seq(
          ("Delayed", 1, None, Seq("#delayed_tasks")),
          ("Earlier task", 2, Some(date2027_01_10), Seq()),
          ("Later task", 2, Some(date2027_02_15), Seq()),
          ("Unsorted", 1, None, Seq("#todo_unsorted")),
        ),
      )

      val res = Helpers.await(
        call(
          controller.processDelayedTasks(testSecret),
          FakeRequest(GET, s"/externalapi/processdelayedtasks/$testSecret/"),
        )
      )

      res.header.status mustEqual BAD_REQUEST
      val body = contentAsString(Future.successful(res))
      body must contain(s"Invalid delayed tasks in document 'TODO' (id=${doc.id}):")
      body must contain("not in reverse chronological order")
      body must contain("- 'Earlier task' (2027-01-10) comes before 'Later task' (2027-02-15)")
    }

    "succeed when #delayed_tasks has children without dates and no tasks in document have delayedUntil" in
      new WithApplication {
        implicit val mat = app.materializer
        val controller = createController(Helpers.stubControllerComponents(), app.environment)
        persistTasks(
          "TODO",
          Seq(
            ("Delayed", 1, None, Seq("#delayed_tasks")),
            ("Undated child", 2, None, Seq()),
            ("Unsorted", 1, None, Seq("#todo_unsorted")),
          ),
        )

        val res = Helpers.await(
          call(
            controller.processDelayedTasks(testSecret),
            FakeRequest(GET, s"/externalapi/processdelayedtasks/$testSecret/"),
          )
        )

        res.header.status mustEqual OK
      }
  }

  "GET /externalapi/gettasks/:docId/:parentTag/:secret/" should {
    "return tasks under parentTag with normalized indentation and delayedUntil" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTaskSpecs(
        "TODO",
        Seq(
          TaskSpec("Header outside", indent = 1),
          TaskSpec("Delayed", indent = 1, tags = Seq("#delayed_tasks"), collapsed = true),
          TaskSpec("Future task", indent = 2, delayedUntil = Some(date2027_01_10)),
          TaskSpec("Subtask", indent = 3, checked = true),
          TaskSpec("Unsorted", indent = 1, tags = Seq("#todo_unsorted")),
        ),
      )

      val res = Helpers.await(
        call(
          controller.getTasks(doc.id.toString, "%23delayed_tasks", testSecret),
          FakeRequest(GET, s"/externalapi/gettasks/${doc.id}/%23delayed_tasks/$testSecret/"),
        )
      )

      val docTasks = entityAccess
        .newQuerySync[TaskEntity]()
        .filter(ModelFields.TaskEntity.documentId === doc.id)
        .data()
        .sorted

      res.header.status mustEqual OK
      Json.parse(contentAsString(Future.successful(res))) mustEqual Json.arr(
        Json.obj(
          "id" -> docTasks(1).id,
          "contentHtml" -> "Delayed",
          "indentation" -> 0,
          "collapsed" -> true,
          "checked" -> false,
          "tags" -> Json.arr("#delayed_tasks"),
        ),
        Json.obj(
          "id" -> docTasks(2).id,
          "contentHtml" -> "Future task",
          "indentation" -> 1,
          "collapsed" -> false,
          "checked" -> false,
          "tags" -> Json.arr(),
          "delayedUntil" -> "2027-01-10",
        ),
        Json.obj(
          "id" -> docTasks(3).id,
          "contentHtml" -> "Subtask",
          "indentation" -> 2,
          "collapsed" -> false,
          "checked" -> true,
          "tags" -> Json.arr(),
        ),
      )
    }

    "return 400 text/plain when parent tag is missing via global ExternalApi error handling" in
      new WithApplication {
        implicit val mat = app.materializer
        val controller = createController(Helpers.stubControllerComponents(), app.environment)
        val doc = persistTasks("TODO", Seq(("Some task", 1, None, Seq())))

        val res = Helpers.await(
          call(
            controller.getTasks(doc.id.toString, "%23missing_tag", testSecret),
            FakeRequest(GET, s"/externalapi/gettasks/${doc.id}/%23missing_tag/$testSecret/"),
          )
        )

        res.header.status mustEqual BAD_REQUEST
        contentType(Future.successful(res)) mustEqual Some("text/plain")
        contentAsString(Future.successful(res)) must contain("Could not find #missing_tag")
      }

    "route both /externalapi/gettasks/ and legacy /externalapi/gettasksasjson/" in new WithApplication {
      val newRouteRes = route(
        app,
        FakeRequest(GET, "/externalapi/gettasks/999999/%23delayed_tasks/testsecret/"),
      ).get
      status(newRouteRes) mustEqual BAD_REQUEST
      contentAsString(newRouteRes) must contain("Could not find entry with id=999999")

      val legacyRouteRes = route(
        app,
        FakeRequest(GET, "/externalapi/gettasksasjson/999999/%23delayed_tasks/testsecret/"),
      ).get
      status(legacyRouteRes) mustEqual BAD_REQUEST
      contentAsString(legacyRouteRes) must contain("Could not find entry with id=999999")
    }
  }

  "GET /externalapi/getalltasks/:docId/:secret/" should {
    "return all tasks in document order preserving indentation, flags, tags, and delayedUntil" in
      new WithApplication {
        implicit val mat = app.materializer
        val controller = createController(Helpers.stubControllerComponents(), app.environment)
        val doc = persistTaskSpecs(
          "TODO",
          Seq(
            TaskSpec("Delayed", indent = 1, tags = Seq("#delayed_tasks"), collapsed = true),
            TaskSpec("Future task", indent = 2, delayedUntil = Some(date2027_01_10)),
            TaskSpec("Unsorted", indent = 1, tags = Seq("#todo_unsorted")),
            TaskSpec("Done task", indent = 2, checked = true),
            TaskSpec("Open task", indent = 2, tags = Seq("#robot"), collapsed = true),
            TaskSpec("Nested detail", indent = 3),
          ),
        )
        // Persist a second document to ensure tasks are scoped to the requested document
        persistTaskSpecs("Other doc", Seq(TaskSpec("Other doc task", indent = 0)))

        val res = Helpers.await(
          call(
            controller.getAllTasks(doc.id.toString, testSecret),
            FakeRequest(GET, s"/externalapi/getalltasks/${doc.id}/$testSecret/"),
          )
        )

        val docTasks = entityAccess
          .newQuerySync[TaskEntity]()
          .filter(ModelFields.TaskEntity.documentId === doc.id)
          .data()
          .sorted

        res.header.status mustEqual OK
        Json.parse(contentAsString(Future.successful(res))) mustEqual Json.arr(
          Json.obj(
            "id" -> docTasks(0).id,
            "contentHtml" -> "Delayed",
            "indentation" -> 1,
            "collapsed" -> true,
            "checked" -> false,
            "tags" -> Json.arr("#delayed_tasks"),
          ),
          Json.obj(
            "id" -> docTasks(1).id,
            "contentHtml" -> "Future task",
            "indentation" -> 2,
            "collapsed" -> false,
            "checked" -> false,
            "tags" -> Json.arr(),
            "delayedUntil" -> "2027-01-10",
          ),
          Json.obj(
            "id" -> docTasks(2).id,
            "contentHtml" -> "Unsorted",
            "indentation" -> 1,
            "collapsed" -> false,
            "checked" -> false,
            "tags" -> Json.arr("#todo_unsorted"),
          ),
          Json.obj(
            "id" -> docTasks(3).id,
            "contentHtml" -> "Done task",
            "indentation" -> 2,
            "collapsed" -> false,
            "checked" -> true,
            "tags" -> Json.arr(),
          ),
          Json.obj(
            "id" -> docTasks(4).id,
            "contentHtml" -> "Open task",
            "indentation" -> 2,
            "collapsed" -> true,
            "checked" -> false,
            "tags" -> Json.arr("#robot"),
          ),
          Json.obj(
            "id" -> docTasks(5).id,
            "contentHtml" -> "Nested detail",
            "indentation" -> 3,
            "collapsed" -> false,
            "checked" -> false,
            "tags" -> Json.arr(),
          ),
        )
      }

    "return an empty JSON array for a document with no tasks" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTaskSpecs("Empty", Seq())

      val res = Helpers.await(
        call(
          controller.getAllTasks(doc.id.toString, testSecret),
          FakeRequest(GET, s"/externalapi/getalltasks/${doc.id}/$testSecret/"),
        )
      )

      res.header.status mustEqual OK
      contentAsString(Future.successful(res)) mustEqual "[]"
    }

    "return 400 text/plain when document does not exist" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)

      val res = Helpers.await(
        call(
          controller.getAllTasks("999999", testSecret),
          FakeRequest(GET, s"/externalapi/getalltasks/999999/$testSecret/"),
        )
      )

      res.header.status mustEqual BAD_REQUEST
      contentType(Future.successful(res)) mustEqual Some("text/plain")
      contentAsString(Future.successful(res)) must contain("Could not find entry with id=999999")
    }

    "reject requests with an invalid application secret" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTaskSpecs("TODO", Seq())

      Helpers.await(
        call(
          controller.getAllTasks(doc.id.toString, "wrong-secret"),
          FakeRequest(GET, s"/externalapi/getalltasks/${doc.id}/wrong-secret/"),
        )
      ) must throwA[IllegalArgumentException]("Invalid application secret")
    }
  }

  "POST /externalapi/deletetask/:docId/:secret/" should {
    "delete the target task and all its descendants when includeChildren=true" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTaskSpecs(
        "TODO",
        Seq(
          TaskSpec("Unsorted", indent = 1, tags = Seq("#todo_unsorted")),
          TaskSpec("Keep before", indent = 2),
          TaskSpec("Robot", indent = 2, collapsed = true),
          TaskSpec("Child 1", indent = 3),
          TaskSpec("Grandchild 1a", indent = 4),
          TaskSpec("Child 2", indent = 3),
          TaskSpec("Sibling after", indent = 2),
          TaskSpec("Sibling child", indent = 3),
        ),
      )
      val persistedTasks = entityAccess
        .newQuerySync[TaskEntity]()
        .filter(ModelFields.TaskEntity.documentId === doc.id)
        .data()
        .sorted
      val robotTask = persistedTasks(2)

      val payload = Json.obj("taskId" -> robotTask.id, "includeChildren" -> true).toString()
      val res = Helpers.await(
        call(
          controller.deleteTask(doc.id.toString, testSecret),
          FakeRequest(POST, s"/externalapi/deletetask/${doc.id}/$testSecret/")
            .withHeaders("Content-Type" -> "text/plain; charset=utf-8")
            .withBody(payload),
        )
      )

      res.header.status mustEqual OK
      val body = contentAsString(Future.successful(res))
      body must startWith("OK\n")
      body must contain("Deleted 4 tasks.")

      val remaining = entityAccess
        .newQuerySync[TaskEntity]()
        .filter(ModelFields.TaskEntity.documentId === doc.id)
        .data()
        .sorted
      remaining.map(_.contentHtml) mustEqual Seq(
        "Unsorted",
        "Keep before",
        "Sibling after",
        "Sibling child",
      )
    }

    "delete only the target task when includeChildren=false" in new WithApplication {
      implicit val mat = app.materializer
      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTaskSpecs(
        "TODO",
        Seq(
          TaskSpec("Parent", indent = 1),
          TaskSpec("Child", indent = 2),
          TaskSpec("Sibling", indent = 1),
        ),
      )
      val persistedTasks = entityAccess
        .newQuerySync[TaskEntity]()
        .filter(ModelFields.TaskEntity.documentId === doc.id)
        .data()
        .sorted
      val parentTask = persistedTasks.head

      val payload = Json.obj("taskId" -> parentTask.id, "includeChildren" -> false).toString()
      val res = Helpers.await(
        call(
          controller.deleteTask(doc.id.toString, testSecret),
          FakeRequest(POST, s"/externalapi/deletetask/${doc.id}/$testSecret/")
            .withHeaders("Content-Type" -> "application/json")
            .withBody(payload),
        )
      )

      res.header.status mustEqual OK
      contentAsString(Future.successful(res)) must contain("Deleted 1 tasks.")

      val remaining = entityAccess
        .newQuerySync[TaskEntity]()
        .filter(ModelFields.TaskEntity.documentId === doc.id)
        .data()
        .sorted
      remaining.map(_.contentHtml) mustEqual Seq("Child", "Sibling")
    }

    "return 400 text/plain when task does not exist in document, document does not exist, or body is invalid" in
      new WithApplication {
        implicit val mat = app.materializer
        val controller = createController(Helpers.stubControllerComponents(), app.environment)
        val doc = persistTaskSpecs("TODO", Seq(TaskSpec("Task in doc", indent = 1)))
        val otherDoc = persistTaskSpecs("Other", Seq(TaskSpec("Task in other doc", indent = 1)))
        val otherTask = entityAccess
          .newQuerySync[TaskEntity]()
          .filter(ModelFields.TaskEntity.documentId === otherDoc.id)
          .data()
          .head

        // Task ID belonging to another document must be rejected
        val wrongDocRes = Helpers.await(
          call(
            controller.deleteTask(doc.id.toString, testSecret),
            FakeRequest(POST, s"/externalapi/deletetask/${doc.id}/$testSecret/")
              .withBody(Json.obj("taskId" -> otherTask.id, "includeChildren" -> true).toString()),
          )
        )
        wrongDocRes.header.status mustEqual BAD_REQUEST
        contentAsString(Future.successful(wrongDocRes)) must contain(
          s"Could not find task with id=${otherTask.id}"
        )

        // Non-existent document
        val missingDocRes = Helpers.await(
          call(
            controller.deleteTask("999999", testSecret),
            FakeRequest(POST, s"/externalapi/deletetask/999999/$testSecret/")
              .withBody(Json.obj("taskId" -> 123L, "includeChildren" -> true).toString()),
          )
        )
        missingDocRes.header.status mustEqual BAD_REQUEST
        contentAsString(Future.successful(missingDocRes)) must contain("Could not find entry with id=999999")

        // Missing includeChildren
        val missingFieldRes = Helpers.await(
          call(
            controller.deleteTask(doc.id.toString, testSecret),
            FakeRequest(POST, s"/externalapi/deletetask/${doc.id}/$testSecret/")
              .withBody(Json.obj("taskId" -> 123L).toString()),
          )
        )
        missingFieldRes.header.status mustEqual BAD_REQUEST
        contentAsString(Future.successful(missingFieldRes)) must contain("includeChildren")

        // Invalid JSON
        val badJsonRes = Helpers.await(
          call(
            controller.deleteTask(doc.id.toString, testSecret),
            FakeRequest(POST, s"/externalapi/deletetask/${doc.id}/$testSecret/")
              .withBody("not json"),
          )
        )
        badJsonRes.header.status mustEqual BAD_REQUEST
        contentAsString(Future.successful(badJsonRes)) must contain("valid JSON object")
      }

    "route POST /externalapi/deletetask/:docId/:secret/ and reject invalid secret" in new WithApplication {
      implicit val mat = app.materializer
      val routedRes = route(
        app,
        FakeRequest(POST, "/externalapi/deletetask/999999/testsecret/")
          .withHeaders("Content-Type" -> "text/plain; charset=utf-8")
          .withTextBody(Json.obj("taskId" -> 123L, "includeChildren" -> true).toString()),
      ).get
      status(routedRes) mustEqual BAD_REQUEST
      contentAsString(routedRes) must contain("Could not find entry with id=999999")

      val controller = createController(Helpers.stubControllerComponents(), app.environment)
      val doc = persistTaskSpecs("TODO", Seq())
      Helpers.await(
        call(
          controller.deleteTask(doc.id.toString, "wrong-secret"),
          FakeRequest(POST, s"/externalapi/deletetask/${doc.id}/wrong-secret/")
            .withBody(Json.obj("taskId" -> 123L, "includeChildren" -> true).toString()),
        )
      ) must throwA[IllegalArgumentException]("Invalid application secret")
    }
  }
}
