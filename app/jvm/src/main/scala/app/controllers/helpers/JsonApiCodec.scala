package app.controllers.helpers

import java.time.Instant

import app.models.access.ModelFields
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import app.models.document.TaskEntity
import app.models.user.User
import hydro.common.OrderToken
import hydro.common.time.LocalDateTime
import hydro.common.time.LocalDateTimes
import hydro.models.UpdatableEntity.LastUpdateTime
import hydro.models.access.ModelField
import hydro.models.modification.EntityModification
import hydro.models.modification.EntityType
import play.api.libs.json._

import scala.collection.immutable.Seq

/**
 * Play JSON serialization and deserialization for the `/api/v1/` mobile client API.
 */
object JsonApiCodec {

  final class ForbiddenEntityModificationException(message: String) extends RuntimeException(message)

  // **************** Encoders **************** //
  def userToJson(user: User): JsObject = {
    Json.obj(
      "id" -> user.id,
      "loginName" -> user.loginName,
      "name" -> user.name,
      "isAdmin" -> user.isAdmin,
    )
  }

  def orderTokenToJson(token: OrderToken): JsArray = {
    JsArray(token.parts.map(p => JsNumber(p)))
  }

  def localDateTimeToJson(ldt: LocalDateTime): JsString = {
    val d = ldt.toLocalDate
    val t = ldt.toLocalTime
    JsString(
      f"${d.getYear}%04d-${d.getMonthValue}%02d-${d.getDayOfMonth}%02d" +
        f"T${t.getHour}%02d:${t.getMinute}%02d:${t.getSecond}%02d"
    )
  }

  def lastUpdateTimeToJson(lut: LastUpdateTime): JsObject = {
    Json.obj(
      "timePerField" -> JsObject(
        lut.timePerField.map { case (field, instant) =>
          field.name -> JsString(instant.toString)
        }.toSeq
      ),
      "otherFieldsTime" -> lut.otherFieldsTime.fold[JsValue](JsNull)(i => JsString(i.toString)),
    )
  }

  def documentToJson(doc: DocumentEntity): JsObject = {
    Json.obj(
      "id" -> doc.id,
      "name" -> doc.name,
      "lastUpdateTime" -> lastUpdateTimeToJson(doc.lastUpdateTime),
    )
  }

  def documentPermissionToJson(perm: DocumentPermissionAndPlacement): JsObject = {
    Json.obj(
      "id" -> perm.id,
      "documentId" -> perm.documentId,
      "userId" -> perm.userId,
      "orderToken" -> orderTokenToJson(perm.orderToken),
      "lastUpdateTime" -> lastUpdateTimeToJson(perm.lastUpdateTime),
    )
  }

  def taskToJson(task: TaskEntity): JsObject = {
    Json.obj(
      "id" -> task.id,
      "documentId" -> task.documentId,
      "contentHtml" -> task.contentHtml,
      "orderToken" -> orderTokenToJson(task.orderToken),
      "indentation" -> task.indentation,
      "collapsed" -> task.collapsed,
      "checked" -> task.checked,
      "delayedUntil" -> task.delayedUntil.fold[JsValue](JsNull)(localDateTimeToJson),
      "tags" -> JsArray(task.tags.map(JsString)),
      "lastContentModifierUserId" -> task.lastContentModifierUserId,
      "lastUpdateTime" -> lastUpdateTimeToJson(task.lastUpdateTime),
    )
  }

  /**
   * Serializes an `EntityModification` for the mobile API, returning `None` for entity types excluded from
   * mobile sync (`User`).
   */
  def modificationToJson(modification: EntityModification): Option[JsObject] = {
    modification.entityType match {
      case User.Type =>
        None

      case TaskEntity.Type =>
        Some(encodeTypedModification("TaskEntity", modification, e => taskToJson(e.asInstanceOf[TaskEntity])))

      case DocumentEntity.Type =>
        Some(
          encodeTypedModification(
            "DocumentEntity",
            modification,
            e => documentToJson(e.asInstanceOf[DocumentEntity]),
          )
        )

      case DocumentPermissionAndPlacement.Type =>
        Some(
          encodeTypedModification(
            "DocumentPermissionAndPlacement",
            modification,
            e => documentPermissionToJson(e.asInstanceOf[DocumentPermissionAndPlacement]),
          )
        )
    }
  }

  private def encodeTypedModification(
      entityTypeName: String,
      modification: EntityModification,
      entityEncoder: Any => JsObject,
  ): JsObject = {
    modification match {
      case EntityModification.Add(entity) =>
        Json.obj(
          "op" -> "add",
          "entityType" -> entityTypeName,
          "entityId" -> modification.entityId,
          "entity" -> entityEncoder(entity),
        )
      case EntityModification.Update(entity) =>
        Json.obj(
          "op" -> "update",
          "entityType" -> entityTypeName,
          "entityId" -> modification.entityId,
          "entity" -> entityEncoder(entity),
        )
      case EntityModification.Remove(entityId) =>
        Json.obj(
          "op" -> "remove",
          "entityType" -> entityTypeName,
          "entityId" -> entityId,
        )
    }
  }

  // **************** Decoders **************** //
  def orderTokenFromJson(js: JsValue): OrderToken = {
    js match {
      case JsArray(elems) =>
        val parts = elems.map {
          case JsNumber(bd) if bd.isValidInt => bd.toIntExact
          case other                         => throw new IllegalArgumentException(s"Invalid OrderToken element: $other")
        }.toList
        OrderToken(parts)
      case other =>
        throw new IllegalArgumentException(s"Expected array for orderToken, got: $other")
    }
  }

  def localDateTimeFromJson(js: JsValue): LocalDateTime = {
    js match {
      case JsString(str) =>
        LocalDateTimes.ofJavaLocalDateTime(java.time.LocalDateTime.parse(str))
      case other =>
        throw new IllegalArgumentException(s"Expected ISO-8601 LocalDateTime string, got: $other")
    }
  }

  def lastUpdateTimeFromJson(js: JsValue, entityType: EntityType.any): LastUpdateTime = {
    val obj = requireJsObject(js, "lastUpdateTime")
    val fieldsByName: Map[String, ModelField.any] =
      ModelFields.allFieldsOfEntity(entityType).map(f => f.name -> f).toMap

    val timePerField: Map[ModelField.any, Instant] = (obj \ "timePerField").toOption match {
      case None | Some(JsNull) => Map.empty
      case Some(JsObject(entries)) =>
        entries.map { case (fieldName, valueJs) =>
          val field = fieldsByName.getOrElse(
            fieldName,
            throw new IllegalArgumentException(s"Unknown field '$fieldName' for ${entityType.name}"),
          )
          val instantStr = valueJs match {
            case JsString(s) => s
            case other =>
              throw new IllegalArgumentException(s"Expected ISO-8601 Instant for '$fieldName', got: $other")
          }
          field -> Instant.parse(instantStr)
        }.toMap
      case Some(other) =>
        throw new IllegalArgumentException(s"Expected object for timePerField, got: $other")
    }

    val otherFieldsTime: Option[Instant] = (obj \ "otherFieldsTime").toOption match {
      case None | Some(JsNull) => None
      case Some(JsString(s))   => Some(Instant.parse(s))
      case Some(other) =>
        throw new IllegalArgumentException(
          s"Expected ISO-8601 Instant or null for otherFieldsTime, got: $other"
        )
    }

    LastUpdateTime(timePerField = timePerField, otherFieldsTime = otherFieldsTime).canonicalized
  }

  def documentFromJson(js: JsValue): DocumentEntity = {
    val obj = requireJsObject(js, "DocumentEntity")
    DocumentEntity(
      name = requireField[String](obj, "name"),
      idOption = Some(requireField[Long](obj, "id")),
      lastUpdateTime = parseOptionalLastUpdateTime(obj, DocumentEntity.Type),
    )
  }

  def documentPermissionFromJson(js: JsValue): DocumentPermissionAndPlacement = {
    val obj = requireJsObject(js, "DocumentPermissionAndPlacement")
    DocumentPermissionAndPlacement(
      documentId = requireField[Long](obj, "documentId"),
      userId = requireField[Long](obj, "userId"),
      orderToken = orderTokenFromJson(requireRawField(obj, "orderToken")),
      idOption = Some(requireField[Long](obj, "id")),
      lastUpdateTime = parseOptionalLastUpdateTime(obj, DocumentPermissionAndPlacement.Type),
    )
  }

  def taskFromJson(js: JsValue): TaskEntity = {
    val obj = requireJsObject(js, "TaskEntity")
    val delayedUntil: Option[LocalDateTime] = (obj \ "delayedUntil").toOption match {
      case None | Some(JsNull) => None
      case Some(value)         => Some(localDateTimeFromJson(value))
    }
    val tags: Seq[String] = (obj \ "tags").toOption match {
      case None | Some(JsNull) => Seq.empty
      case Some(JsArray(elems)) =>
        elems.map {
          case JsString(s) => s
          case other       => throw new IllegalArgumentException(s"Expected string in tags array, got: $other")
        }.toVector
      case Some(other) =>
        throw new IllegalArgumentException(s"Expected array for tags, got: $other")
    }

    TaskEntity(
      documentId = requireField[Long](obj, "documentId"),
      contentHtml = requireField[String](obj, "contentHtml"),
      orderToken = orderTokenFromJson(requireRawField(obj, "orderToken")),
      indentation = requireField[Int](obj, "indentation"),
      collapsed = requireField[Boolean](obj, "collapsed"),
      checked = requireField[Boolean](obj, "checked"),
      delayedUntil = delayedUntil,
      tags = tags,
      lastContentModifierUserId = requireField[Long](obj, "lastContentModifierUserId"),
      idOption = Some(requireField[Long](obj, "id")),
      lastUpdateTime = parseOptionalLastUpdateTime(obj, TaskEntity.Type),
    )
  }

  def modificationFromJson(js: JsValue): EntityModification = {
    val obj = requireJsObject(js, "EntityModification")
    val op = requireField[String](obj, "op")
    val entityTypeName = requireField[String](obj, "entityType")
    val entityId = requireField[Long](obj, "entityId")

    entityTypeName match {
      case "User" =>
        throw new ForbiddenEntityModificationException(
          "Modifying User entities is not permitted via /api/v1/"
        )

      case "TaskEntity" =>
        decodeTypedModification(op, entityId, obj, taskFromJson)(TaskEntity.Type)

      case "DocumentEntity" =>
        decodeTypedModification(op, entityId, obj, documentFromJson)(DocumentEntity.Type)

      case "DocumentPermissionAndPlacement" =>
        decodeTypedModification(op, entityId, obj, documentPermissionFromJson)(
          DocumentPermissionAndPlacement.Type
        )

      case other =>
        throw new IllegalArgumentException(s"Unsupported entityType: '$other'")
    }
  }

  private def decodeTypedModification[E <: hydro.models.UpdatableEntity](
      op: String,
      entityId: Long,
      obj: JsObject,
      entityDecoder: JsValue => E,
  )(implicit entityType: EntityType[E]): EntityModification = {
    op match {
      case "add" =>
        val entity = entityDecoder(requireRawField(obj, "entity"))
        require(entity.id == entityId, s"entityId=$entityId does not match entity.id=${entity.id}")
        EntityModification.Add(entity)

      case "update" =>
        val entity = entityDecoder(requireRawField(obj, "entity"))
        require(entity.id == entityId, s"entityId=$entityId does not match entity.id=${entity.id}")
        EntityModification.Update(entity)

      case "remove" =>
        EntityModification.Remove[E](entityId)

      case other =>
        throw new IllegalArgumentException(s"Unsupported modification op: '$other'")
    }
  }

  private def parseOptionalLastUpdateTime(obj: JsObject, entityType: EntityType.any): LastUpdateTime = {
    (obj \ "lastUpdateTime").toOption match {
      case None | Some(JsNull) => LastUpdateTime.neverUpdated
      case Some(value)         => lastUpdateTimeFromJson(value, entityType)
    }
  }

  private def requireJsObject(js: JsValue, label: String): JsObject = {
    js match {
      case obj: JsObject => obj
      case other         => throw new IllegalArgumentException(s"Expected JSON object for $label, got: $other")
    }
  }

  private def requireRawField(obj: JsObject, field: String): JsValue = {
    (obj \ field).toOption.getOrElse(throw new IllegalArgumentException(s"Missing required field '$field'"))
  }

  private def requireField[T: Reads](obj: JsObject, field: String): T = {
    val raw = requireRawField(obj, field)
    raw.validate[T] match {
      case JsSuccess(value, _) => value
      case JsError(_)          => throw new IllegalArgumentException(s"Invalid value for field '$field': $raw")
    }
  }
}
