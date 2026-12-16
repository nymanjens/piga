package app.api

import java.nio.ByteBuffer

import app.api.ScalaJsApi._
import app.models.document.DocumentEntity
import hydro.models.modification.EntityModification
import hydro.models.modification.EntityType
import autowire._
import boopickle.Default._
import app.api.Picklers._
import hydro.api.PicklableDbQuery
import hydro.api.ScalaJsApiRequest
import hydro.common.JsLoggingUtils.logExceptions
import hydro.models.Entity
import hydro.models.access.DbQuery
import org.scalajs.dom

import scala.collection.immutable.Seq
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js.typedarray._

trait ScalaJsApiClient {

  def getInitialData(): Future[GetInitialDataResponse]
  def getAllEntities(types: Seq[EntityType.any]): Future[GetAllEntitiesResponse]
  def persistEntityModifications(
      modifications: Seq[EntityModification],
      waitUntilQueryReflectsModifications: Boolean,
  ): Future[Unit]
  def executeDataQuery[E <: Entity](dbQuery: DbQuery[E]): Future[Seq[E]]
  def executeCountQuery(dbQuery: DbQuery[_ <: Entity]): Future[Int]
  def upsertUser(userPrototype: UserPrototype): Future[Unit]
}

object ScalaJsApiClient {

  final class UnauthorizedException(message: String = "Session expired or unauthorized (HTTP 401)")
      extends RuntimeException(message)

  final class Impl extends ScalaJsApiClient {

    override def getInitialData() = {
      HttpGetAutowireClient[ScalaJsApi].getInitialData().call()
    }

    override def getAllEntities(types: Seq[EntityType.any]) = {
      HttpPostAutowireClient[ScalaJsApi].getAllEntities(types).call()
    }

    override def persistEntityModifications(
        modifications: Seq[EntityModification],
        waitUntilQueryReflectsModifications: Boolean,
    ) = {
      HttpPostAutowireClient[ScalaJsApi]
        .persistEntityModifications(
          modifications,
          waitUntilQueryReflectsModifications,
        )
        .call()
    }

    override def executeDataQuery[E <: Entity](dbQuery: DbQuery[E]) = {
      val picklableDbQuery = PicklableDbQuery.fromRegular(dbQuery)
      HttpPostAutowireClient[ScalaJsApi]
        .executeDataQuery(picklableDbQuery)
        .call()
        .map(_.asInstanceOf[Seq[E]])
    }

    override def executeCountQuery(dbQuery: DbQuery[_ <: Entity]) = {
      val picklableDbQuery = PicklableDbQuery.fromRegular(dbQuery)
      HttpPostAutowireClient[ScalaJsApi].executeCountQuery(picklableDbQuery).call()
    }

    override def upsertUser(userPrototype: UserPrototype) = {
      HttpPostAutowireClient[ScalaJsApi].upsertUser(userPrototype).call()
    }

    private val requestTimeoutMillis = 30000

    private def handleAjaxResponse(future: Future[dom.XMLHttpRequest]): Future[ByteBuffer] = {
      future
        .map { r =>
          val contentType = Option(r.getResponseHeader("Content-Type")).getOrElse("")
          if (contentType.toLowerCase.startsWith("text/html")) {
            throw new UnauthorizedException(
              s"Received HTML response instead of binary API payload (status=${r.status})"
            )
          }
          TypedArrayBuffer.wrap(r.response.asInstanceOf[ArrayBuffer])
        }
        .recoverWith {
          case e: dom.ext.AjaxException if e.xhr.status == 401 =>
            Future.failed(new UnauthorizedException())
        }
    }

    private object HttpPostAutowireClient extends autowire.Client[ByteBuffer, Pickler, Pickler] {
      override def doCall(req: Request): Future[ByteBuffer] = {
        handleAjaxResponse(
          dom.ext.Ajax.post(
            url = "/scalajsapi/" + req.path.last,
            data = Pickle.intoBytes(req.args),
            timeout = requestTimeoutMillis,
            responseType = "arraybuffer",
            headers = Map("Content-Type" -> "application/octet-stream"),
          )
        )
      }

      override def read[Result: Pickler](p: ByteBuffer) = Unpickle[Result].fromBytes(p)
      override def write[Result: Pickler](r: Result) = Pickle.intoBytes(r)
    }

    private object HttpGetAutowireClient extends autowire.Client[ByteBuffer, Pickler, Pickler] {
      override def doCall(req: Request): Future[ByteBuffer] = {
        require(req.args.isEmpty)
        handleAjaxResponse(
          dom.ext.Ajax.get(
            url = "/scalajsapi/" + req.path.last,
            timeout = requestTimeoutMillis,
            responseType = "arraybuffer",
            headers = Map("Content-Type" -> "application/octet-stream"),
          )
        )
      }

      override def read[Result: Pickler](p: ByteBuffer) = Unpickle[Result].fromBytes(p)
      override def write[Result: Pickler](r: Result) = Pickle.intoBytes(r)
    }
  }
}
