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

import scala.async.Async.async
import scala.async.Async.await
import scala.collection.immutable.Seq
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/**
 * Fully-synced EntitySyncLogic that invalidates the local database and reloads the page when an
 * existing document is newly shared with the current user, so the document and its tasks are
 * populated cleanly from the server.
 */
final class AppEntitySyncLogic(
    reloadPage: () => Unit = () => dom.window.location.reload( /* forcedReload = */ true)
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
    val addedPermissionsForCurrentUser = entityModifications.collect {
      case EntityModification.Add(perm: DocumentPermissionAndPlacement) if perm.userId == user.id => perm
    }

    if (addedPermissionsForCurrentUser.nonEmpty) {
      val existingPermissions = await(
        db.queryExecutor[DocumentPermissionAndPlacement]()
          .data(
            DbQuery(
              filter = ModelFields.DocumentPermissionAndPlacement.id isAnyOf addedPermissionsForCurrentUser
                .map(_.id),
              sorting = None,
              limit = None,
            )
          )
      )
      val existingPermissionIds = existingPermissions.map(_.id).toSet
      val addedDocIdsInBatch = entityModifications.collect {
        case EntityModification.Add(doc: DocumentEntity) => doc.id
      }.toSet
      val hasNewlySharedDocument = addedPermissionsForCurrentUser.exists { perm =>
        !existingPermissionIds.contains(perm.id) && !addedDocIdsInBatch.contains(perm.documentId)
      }

      if (hasNewlySharedDocument) {
        await(db.setSingletonValue(SingletonKey.VersionKey, "invalidated"))
        await(db.save())
        reloadPage()
      } else {
        await(delegate.handleEntityModificationUpdate(entityModifications, db))
      }
    } else {
      await(delegate.handleEntityModificationUpdate(entityModifications, db))
    }
  }
}
