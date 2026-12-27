package app.controllers

import hydro.common.time.JavaTimeImplicits._
import app.common.MarkdownConverter
import app.common.MarkdownConverter.ParsedTask
import net.liftweb.json.DefaultFormats
import net.liftweb.json.Serialization

import scala.collection.immutable.Seq
import hydro.models.access.DbQueryImplicits._
import app.models.access.JvmEntityAccess
import app.models.access.ModelFields
import app.models.document.DelayedTasksHelper
import app.models.document.DelayedTasksHelper.TaskUpdateCreator
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import app.models.document.TaskEntity
import app.models.user.User
import app.models.user.Users
import com.google.inject.Inject
import hydro.common.CollectionUtils
import hydro.common.OrderToken
import hydro.common.time.Clock
import hydro.common.ScalaUtils
import hydro.common.time.LocalDateTime
import hydro.controllers.helpers.AuthenticatedAction
import hydro.models.modification.EntityModification
import play.api.i18n.I18nSupport
import play.api.i18n.MessagesApi
import play.api.libs.json.JsObject
import play.api.libs.json.Json
import play.api.mvc._

import java.net.URLDecoder
import java.nio.charset.StandardCharsets
import java.util.Base64
import scala.util.Success
import scala.util.Try
import scala.util.control.NonFatal

final class ExternalApi @Inject() (implicit
    override val messagesApi: MessagesApi,
    components: ControllerComponents,
    entityAccess: JvmEntityAccess,
    playConfiguration: play.api.Configuration,
    env: play.api.Environment,
    clock: Clock,
) extends AbstractController(components)
    with I18nSupport {

  // ********** External API ********** //

  def shareDocument(documentIdString: String, loginName: String, applicationSecret: String) =
    externalApiAction(applicationSecret) {
      val document =
        entityAccess
          .newQuerySync[DocumentEntity]()
          .findById(documentIdString.toLong)
      val user =
        entityAccess
          .newQuerySync[User]()
          .findOne(ModelFields.User.loginName === loginName)
          .getOrElse(throw new IllegalArgumentException(s"Could not find user with loginName=$loginName"))

      requireNoExistingPermissions(user, document)
      val greatestOrderToken = getGreatestDocumentOrderToken(user)

      implicit val issuer = Users.getOrCreateRobotUser()
      entityAccess.persistEntityModifications(
        EntityModification.createAddWithRandomId(
          DocumentPermissionAndPlacement(
            documentId = document.id,
            userId = user.id,
            orderToken = OrderToken.middleBetween(greatestOrderToken, None),
          )
        )
      )

      Ok(s"OK\n")
    }

  def getTasks(
      documentIdString: String,
      parentTagEncoded: String,
      applicationSecret: String,
  ) =
    externalApiAction(applicationSecret) {
      val documentId = documentIdString.toLong
      val parentTag = URLDecoder.decode(parentTagEncoded, "UTF-8")

      // Validate that document exists
      entityAccess
        .newQuerySync[DocumentEntity]()
        .findById(documentId)

      val tasks =
        entityAccess
          .newQuerySync[TaskEntity]()
          .filter(ModelFields.TaskEntity.documentId === documentId)
          .data()
          .sorted

      // Find parent task with given tag
      val parentAndBelow: Seq[TaskEntity] = tasks.dropWhile(t => !(t.tags contains parentTag))

      // Validate that the given tag exists in the document
      require(parentAndBelow.nonEmpty, s"Could not find $parentTag")
      val parent = parentAndBelow.head

      val tasksToReturn = parentAndBelow.takeWhile(t => t == parent || t.indentation > parent.indentation)

      Ok(toJson(tasksToReturn, normalizeIndentation = true))
    }

  def getAllTasks(
      documentIdString: String,
      applicationSecret: String,
  ) =
    externalApiAction(applicationSecret) {
      val documentId = documentIdString.toLong

      // Validate that document exists
      entityAccess
        .newQuerySync[DocumentEntity]()
        .findById(documentId)

      val tasks =
        entityAccess
          .newQuerySync[TaskEntity]()
          .filter(ModelFields.TaskEntity.documentId === documentId)
          .data()
          .sorted

      Ok(toJson(tasks, normalizeIndentation = false))
    }

  def deleteTask(
      documentIdString: String,
      applicationSecret: String,
  ) =
    externalApiJsonAction(applicationSecret) { json =>
      implicit val user = Users.getOrCreateRobotUser()

      val documentId = documentIdString.toLong
      val taskId = (json \ "taskId").asOpt[Long].getOrElse {
        throw new IllegalArgumentException("Missing or invalid 'taskId' (expected integer)")
      }
      val includeChildren = (json \ "includeChildren").asOpt[Boolean].getOrElse {
        throw new IllegalArgumentException("Missing or invalid 'includeChildren' (expected boolean)")
      }

      // Validate that document exists
      entityAccess
        .newQuerySync[DocumentEntity]()
        .findById(documentId)

      val tasks =
        entityAccess
          .newQuerySync[TaskEntity]()
          .filter(ModelFields.TaskEntity.documentId === documentId)
          .data()
          .sorted

      val targetAndBelow = tasks.dropWhile(_.id != taskId)
      require(targetAndBelow.nonEmpty, s"Could not find task with id=$taskId in document $documentId")
      val target = targetAndBelow.head

      val tasksToRemove =
        if (includeChildren) {
          targetAndBelow.takeWhile(t => t == target || t.indentation > target.indentation)
        } else {
          Seq(target)
        }

      entityAccess.persistEntityModifications(
        tasksToRemove.map(EntityModification.createRemove(_))
      )

      Ok(s"OK\n\nDeleted ${tasksToRemove.size} tasks.\n")
    }

  def insertTask(
      documentIdString: String,
      parentTagEncoded: String,
      contentEncoded: String,
      isMarkdown: Boolean,
      extraIndent: Int,
      applicationSecret: String,
  ) =
    externalApiAction(applicationSecret) {
      implicit val user = Users.getOrCreateRobotUser()

      insertTaskInternal(documentIdString, parentTagEncoded, contentEncoded, isMarkdown, extraIndent)

      Ok(s"OK\n")
    }

  def regenerateOrderTokens(dryOrWetRun: String, applicationSecret: String) =
    externalApiAction(applicationSecret) {
      val allDocuments = entityAccess.newQuerySync[DocumentEntity]().data()

      val resultString = new StringBuilder()
      for (document <- allDocuments) {
        resultString.append(s"Processing document ${document.id}: ${document.name}\n")
        val allTasksInDocument = entityAccess
          .newQuerySync[TaskEntity]()
          .filter(ModelFields.TaskEntity.documentId === document.id)
          .data()
          .sortBy(_.orderToken)

        val orderTokens = allTasksInDocument.map(_.orderToken)

        resultString.append(s"  Found ${orderTokens.size} tasks\n")
        if (orderTokens.distinct != orderTokens) {
          resultString.append(
            s"  !! Found ${orderTokens.size - orderTokens.distinct.size} tasks with duplicate order tokens\n"
          )
        }

        val newOrderTokens = OrderToken.evenlyDistributedValuesBetween(
          allTasksInDocument.size,
          lowerExclusive = None,
          higherExclusive = None,
        )
        val taskUpdates =
          for {
            (task, newOrderToken) <- allTasksInDocument zip newOrderTokens
            if task.orderToken != newOrderToken
          } yield EntityModification.createUpdate(
            task.copy(orderToken = newOrderToken),
            Seq(ModelFields.TaskEntity.orderToken),
          )

        dryOrWetRun match {
          case "dry" =>
            resultString.append(s"  Would apply ${taskUpdates.size} updates in wet run\n")
          case "wet" =>
            entityAccess.persistEntityModifications(taskUpdates)(Users.getOrCreateRobotUser())
            resultString.append(s"  Applied ${taskUpdates.size} updates\n")
        }

        resultString.append("  Done\n")
        resultString.append("\n")
      }

      Ok(s"OK\n\n$resultString")
    }

  def processDelayedTasks(applicationSecret: String) = externalApiAction(applicationSecret) {
    implicit val user = Users.getOrCreateRobotUser()

    val allDocuments = entityAccess.newQuerySync[DocumentEntity]().data()
    var movedTasksCount = 0
    val resultString = new StringBuilder()

    for (document <- allDocuments) {
      try {
        val tasks = entityAccess
          .newQuerySync[TaskEntity]()
          .filter(ModelFields.TaskEntity.documentId === document.id)
          .data()
          .sorted
        val delayedTasksHelper = DelayedTasksHelper[TaskEntity, EntityModification](
          tasks,
          taskIndentation = _.indentation,
          taskDelayedUntil = _.delayedUntil,
          taskTags = _.tags,
          taskOrderToken = _.orderToken,
          taskCollapsed = _.collapsed,
          taskDescription = formatTaskDescription,
          taskUpdateCreator = new TaskUpdateCreator[TaskEntity, EntityModification] {
            override def createUpdate(
                task: TaskEntity,
                orderToken: OrderToken,
                indentation: Int,
                delayedUntil: Option[LocalDateTime],
                collapsed: Boolean,
            ): EntityModification = EntityModification.createUpdate(
              task.copy(
                orderToken = orderToken,
                indentation = indentation,
                delayedUntil = delayedUntil,
                collapsed = collapsed,
              ),
              Seq(
                ModelFields.TaskEntity.orderToken,
                ModelFields.TaskEntity.indentation,
                ModelFields.TaskEntity.delayedUntil,
                ModelFields.TaskEntity.collapsed,
              ),
            )
          },
        )

        if (delayedTasksHelper.containsDelayedTasks()) {
          delayedTasksHelper.validateTasks()

          // Find all root tasks under #delayed_tasks that are due
          val dueRootTasks =
            delayedTasksHelper.delayedRootTasks.filter(
              _.delayedUntil.get.toLocalDate <= clock.now.toLocalDate
            )

          if (dueRootTasks.nonEmpty) {
            val taskUpdates = delayedTasksHelper.toTodoUnsorted(rootTasks = dueRootTasks)
            entityAccess.persistEntityModifications(taskUpdates)
            movedTasksCount += taskUpdates.size
            val debugInfo = s"Moved ${taskUpdates.size} tasks in document ${document.name}"
            println(s"  $debugInfo")
            resultString.append(s"$debugInfo\n")
          }
        }
      } catch {
        case e: IllegalArgumentException =>
          throw new IllegalArgumentException(
            s"Invalid delayed tasks in document '${document.name}' (id=${document.id}): ${e.getMessage}",
            e,
          )
        case NonFatal(e) =>
          throw new RuntimeException(
            s"Error processing delayed tasks in document '${document.name}' (id=${document.id}): ${e.getClass.getSimpleName}: ${e.getMessage}",
            e,
          )
      }
    }

    Ok(s"OK\n\nMoved $movedTasksCount tasks (including children).\n$resultString")
  }

  // ********** Interactive API ********** //

  def interactiveDone() = Action { implicit request =>
    Ok(views.html.doneAndClose())
  }

  def interactiveInsertTask(documentIdString: String, parentTagEncoded: String, contentEncoded: String) =
    AuthenticatedAction(parse.raw) { implicit user => implicit request =>
      insertTaskInternal(documentIdString, parentTagEncoded, contentEncoded, isMarkdown = true)
      Redirect(app.controllers.routes.ExternalApi.interactiveDone())
    }

  // ********** private helper methods ********** //
  private def insertTaskInternal(
      documentIdString: String,
      parentTagEncoded: String,
      contentEncoded: String,
      isMarkdown: Boolean,
      extraIndent: Int = 0,
  )(implicit
      user: User
  ): Unit = {
    val documentId = documentIdString.toLong
    val parentTag = URLDecoder.decode(parentTagEncoded, "UTF-8")
    val content = decodeAsBase64(contentEncoded)
    val parsedTasks =
      if (isMarkdown) MarkdownConverter.markdownToParsedTasks(content)
      else Seq(ParsedTask(html = content.replace("<", "&lt;").replace(">", "&gt;"), relativeIndentation = 0))

    // Validate that document exists
    entityAccess
      .newQuerySync[DocumentEntity]()
      .findById(documentId)

    val tasks =
      entityAccess
        .newQuerySync[TaskEntity]()
        .filter(ModelFields.TaskEntity.documentId === documentId)
        .data()
        .sorted

    // Find parent task with given tag
    val parentAndBelow: Seq[TaskEntity] = tasks.dropWhile(t => !(t.tags contains parentTag))

    // Validate that the given tag exists in the document
    require(parentAndBelow.nonEmpty, s"Could not find $parentTag")
    val parent = parentAndBelow.head

    val orderTokens = {
      val lastChildIndex: Int = {
        var lastChildIndex = 0
        while (
          CollectionUtils.maybeGet(parentAndBelow, lastChildIndex + 1).isDefined &&
          parentAndBelow(lastChildIndex + 1).indentation > parent.indentation
        ) {
          lastChildIndex += 1
        }
        lastChildIndex
      }

      OrderToken.evenlyDistributedValuesBetween(
        numValues = parsedTasks.size,
        lowerExclusive = CollectionUtils.maybeGet(parentAndBelow, lastChildIndex).map(_.orderToken),
        higherExclusive = CollectionUtils.maybeGet(parentAndBelow, lastChildIndex + 1).map(_.orderToken),
      )
    }

    require(orderTokens.size == parsedTasks.size)

    // If this the first task is the only top level task, collapse it because it nicely encapsulates the whole added task
    val collapseFirstTask =
      parsedTasks.size > 1 && parsedTasks.head.relativeIndentation == 0 && parsedTasks.tail.forall(
        _.relativeIndentation > 0
      )

    entityAccess.persistEntityModifications(
      for (((parsedTask, orderToken), i) <- (parsedTasks zip orderTokens).zipWithIndex.toVector) yield {
        EntityModification.createAddWithRandomId(
          TaskEntity(
            documentId = documentId,
            contentHtml = parsedTask.html,
            orderToken = orderToken,
            indentation = parent.indentation + 1 + parsedTask.relativeIndentation + extraIndent,
            collapsed = i == 0 && collapseFirstTask,
            checked = false,
            delayedUntil = None,
            tags = parsedTask.tags,
            lastContentModifierUserId = user.id,
          )
        )
      }
    )
  }

  private def decodeAsBase64(str: String): String = {
    require(str.startsWith("base64:"), str)
    new String(
      Base64.getDecoder.decode(ScalaUtils.stripRequiredPrefix(str, "base64:")),
      StandardCharsets.UTF_8,
    )
  }

  private def getGreatestDocumentOrderToken(user: User): Option[OrderToken] = {
    val allPermissionAndPlacements =
      entityAccess
        .newQuerySync[DocumentPermissionAndPlacement]()
        .filter(ModelFields.DocumentPermissionAndPlacement.userId === user.id)
        .data()

    if (allPermissionAndPlacements.nonEmpty) Some(allPermissionAndPlacements.map(_.orderToken).max) else None
  }

  private def requireNoExistingPermissions(user: User, document: DocumentEntity): Unit = {
    val existingPermissions =
      entityAccess
        .newQuerySync[DocumentPermissionAndPlacement]()
        .filter(ModelFields.DocumentPermissionAndPlacement.documentId === document.id)
        .filter(ModelFields.DocumentPermissionAndPlacement.userId === user.id)
        .data()
    require(
      existingPermissions.isEmpty,
      s"This document has already been shared: existingPermissions = $existingPermissions",
    )

  }

  private def externalApiAction(applicationSecret: String)(block: => Result): Action[AnyContent] = Action {
    runExternalApiAction(applicationSecret)(block)
  }

  private def externalApiJsonAction(applicationSecret: String)(
      block: JsObject => Result
  ): Action[String] =
    Action(parse.tolerantText) { request =>
      runExternalApiAction(applicationSecret) {
        val jsonObj = Try(Json.parse(request.body)) match {
          case Success(obj: JsObject) => obj
          case _                      => throw new IllegalArgumentException("Request body must be a valid JSON object")
        }
        block(jsonObj)
      }
    }

  private def runExternalApiAction(applicationSecret: String)(block: => Result): Result = {
    hydro.controllers.StandardActions.validateApplicationSecret(applicationSecret)
    try {
      block
    } catch {
      case e: IllegalArgumentException =>
        println(s"  ${e.getMessage}")
        BadRequest(s"${e.getMessage}\n")
      case NonFatal(e) =>
        val errorMessage =
          if (e.getClass == classOf[RuntimeException] && e.getCause != null && e.getMessage != null) {
            e.getMessage
          } else {
            s"${e.getClass.getSimpleName}: ${e.getMessage}"
          }
        println(s"  $errorMessage")
        e.printStackTrace()
        InternalServerError(s"$errorMessage\n")
    }
  }

  private def formatTaskDescription(task: TaskEntity): String = {
    val plainText = task.contentHtml
      .replaceAll("<br\\s*/?>", " ")
      .replaceAll("<[^>]*>", "")
      .replace("&amp;", "&")
      .replace("&lt;", "<")
      .replace("&gt;", ">")
      .replace("&quot;", "\"")
      .replace("&#39;", "'")
      .replace("&nbsp;", " ")
      .replaceAll("\\s+", " ")
      .trim
    val truncated =
      if (plainText.isEmpty) "(empty)"
      else if (plainText.length > 80) plainText.take(77) + "..."
      else plainText
    val dateSuffix = task.delayedUntil.map(d => s" (${d.toLocalDate})").getOrElse("")
    s"'$truncated'$dateSuffix"
  }

  private def toJson(tasks: Seq[TaskEntity], normalizeIndentation: Boolean): String = {
    val tasksToSerialize =
      if (normalizeIndentation && tasks.nonEmpty) {
        val root = tasks.head
        tasks.map(t => t.copy(indentation = t.indentation - root.indentation))
      } else {
        tasks
      }

    implicit val formats = DefaultFormats
    Serialization.write(tasksToSerialize.map(JsonSerializableTask.fromTaskEntity))
  }

}
private case class JsonSerializableTask(
    id: Long,
    contentHtml: String,
    indentation: Int,
    collapsed: Boolean,
    checked: Boolean,
    tags: Seq[String],
    delayedUntil: Option[String],
)
private object JsonSerializableTask {
  def fromTaskEntity(taskEntity: TaskEntity): JsonSerializableTask = {
    JsonSerializableTask(
      id = taskEntity.id,
      contentHtml = taskEntity.contentHtml,
      indentation = taskEntity.indentation,
      collapsed = taskEntity.collapsed,
      checked = taskEntity.checked,
      tags = taskEntity.tags,
      delayedUntil = taskEntity.delayedUntil.map(_.toLocalDate.toString),
    )
  }
}
