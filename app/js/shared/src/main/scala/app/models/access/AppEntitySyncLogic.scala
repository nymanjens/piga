package app.models.access

import app.api.ScalaJsApi.UpdateToken
import app.api.ScalaJsApiClient
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import app.models.modification.EntityTypes
import app.models.user.User
import hydro.models.Entity
import hydro.models.access.DbQuery
import hydro.models.access.DbQueryImplicits._
import hydro.models.access.EntitySyncLogic
import hydro.models.access.LocalDatabase
import hydro.models.access.SingletonKey
import hydro.models.modification.EntityModification
import hydro.models.modification.EntityType
import org.scalajs.dom
import org.scalajs.dom.console

import scala.async.Async.async
import scala.async.Async.await
import scala.collection.immutable.Seq
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration._
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/**
 * Fully-synced EntitySyncLogic that invalidates the local database and reloads the page when an
 * existing document is newly shared with the current user, so the document and its tasks are
 * populated cleanly from the server.
 */
final class AppEntitySyncLogic(
    reloadPage: () => Future[Unit] = AppEntitySyncLogic.defaultReloadPage
)(implicit user: User, apiClient: ScalaJsApiClient)
    extends EntitySyncLogic {

  private val delegate = new EntitySyncLogic.FullySynced(EntityTypes.all)

  override def populateLocalDatabaseAndGetUpdateToken(db: LocalDatabase): Future[UpdateToken] =
    delegate.populateLocalDatabaseAndGetUpdateToken(db)

  override def canBeExecutedLocally[E <: Entity: EntityType](
      dbQuery: DbQuery[E],
      db: LocalDatabase,
  ): Future[Boolean] =
    delegate.canBeExecutedLocally(dbQuery, db)

  override def handleEntityModificationUpdate(
      entityModifications: Seq[EntityModification],
      db: LocalDatabase,
  ): Future[Unit] = async {
    val removedPermissionIdsInBatch = entityModifications.collect {
      case m: EntityModification.Remove[_] if m.entityType == DocumentPermissionAndPlacement.Type =>
        m.entityId
    }.toSet
    val addedDocIdsInBatch = entityModifications.collect { case EntityModification.Add(doc: DocumentEntity) =>
      doc.id
    }.toSet
    val candidateAddedPermissions = entityModifications.collect {
      case EntityModification.Add(perm: DocumentPermissionAndPlacement)
          if perm.userId == user.id &&
            !removedPermissionIdsInBatch.contains(perm.id) &&
            !addedDocIdsInBatch.contains(perm.documentId) =>
        perm
    }

    val missingPermissions: Seq[DocumentPermissionAndPlacement] =
      if (candidateAddedPermissions.isEmpty) {
        Seq()
      } else {
        val existingPermissions = await(
          db.queryExecutor[DocumentPermissionAndPlacement]()
            .data(
              DbQuery(
                filter = ModelFields.DocumentPermissionAndPlacement.id isAnyOf candidateAddedPermissions
                  .map(_.id),
                sorting = None,
                limit = None,
              )
            )
        )
        val existingPermissionIds = existingPermissions.map(_.id).toSet
        candidateAddedPermissions.filterNot(perm => existingPermissionIds.contains(perm.id))
      }

    val hasNewlySharedDocument =
      if (missingPermissions.isEmpty) {
        false
      } else {
        // Verify with the server that at least one missing permission still exists. Historical or
        // replayed Add(perm) modifications for permissions that were later removed won't exist on
        // the server (nor in a freshly populated LocalDatabase), so checking the server prevents
        // an infinite reload loop.
        val stillExistingRemotePermissions = await(
          apiClient.executeDataQuery(
            DbQuery(
              filter = ModelFields.DocumentPermissionAndPlacement.id isAnyOf missingPermissions.map(_.id),
              sorting = None,
              limit = None,
            )
          )
        )
        stillExistingRemotePermissions.nonEmpty
      }

    if (hasNewlySharedDocument) {
      console.log("  Detected newly shared document. Invalidating local database and reloading...")
      await(db.setSingletonValue(SingletonKey.VersionKey, "invalidated"))
      await(db.save())
      await(reloadPage())
    } else {
      val staleAddedPermissionIds = missingPermissions.map(_.id).toSet
      val modificationsToApply =
        if (staleAddedPermissionIds.isEmpty) {
          entityModifications
        } else {
          entityModifications.filterNot {
            case EntityModification.Add(perm: DocumentPermissionAndPlacement) =>
              staleAddedPermissionIds.contains(perm.id)
            case _ => false
          }
        }
      await(delegate.handleEntityModificationUpdate(modificationsToApply, db))
    }
  }
}

object AppEntitySyncLogic {
  private var reloadScheduled: Boolean = false

  private val defaultReloadPage: () => Future[Unit] = () => {
    if (!reloadScheduled) {
      reloadScheduled = true
      // Give IndexedDB a moment to commit the transaction (LokiIndexedAdapter resolves saveDatabase()
      // in requestPut.onsuccess before transaction.oncomplete), and return an uncompleted Future so
      // HybridRemoteDatabaseProxy doesn't issue another save() while the page is reloading.
      js.timers.setTimeout(500.milliseconds) {
        dom.window.location.reload( /* forcedReload = */ true)
      }
    }
    Promise[Unit]().future
  }
}
