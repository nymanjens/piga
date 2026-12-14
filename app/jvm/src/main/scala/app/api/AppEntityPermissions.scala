package app.api

import app.api.ScalaJsApi.HydroPushSocketPacket.EntityModificationsWithToken
import app.models.access.JvmEntityAccess
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import app.models.document.TaskEntity
import app.models.user.User
import com.google.common.collect.ImmutableMultimap
import com.google.inject.Inject
import hydro.api.EntityPermissions
import hydro.models.modification.EntityModification
import hydro.models.Entity
import javax.inject.Singleton
import org.reactivestreams.Subscriber
import org.reactivestreams.Subscription

@Singleton
final class AppEntityPermissions @Inject() (implicit
    entityAccess: JvmEntityAccess
) extends EntityPermissions {

  // Initialize ownershipState lazily, mainly to avoid test startup issues
  @volatile private var _ownershipState: OwnershipState = _

  entityAccess.entityModificationPublisher.subscribe(EntityModificationSubscriber)

  // **************** Implementation of EntityPermissions API **************** //
  override def checkAllowedForWrite(modification: EntityModification)(implicit user: User): Unit = {
    EntityPermissions.DefaultImpl.checkAllowedForWrite(modification)

    modification.entityType match {
      case TaskEntity.Type =>
        modification.maybeEntity[TaskEntity] match {
          case Some(e) =>
            require(
              documentToOwners.containsEntry(e.documentId, user.id) ||
                // The very first task in a document is created simultaneously with the document itself, so if there
                // are no owners, allow an edit to happen
                documentToOwners.get(e.documentId).isEmpty,
              s"$user is trying to edit a document (id = ${e.documentId}) that they don't own",
            )
          case None => // Removal by ID is expensive to check and requires the ID, which is very hard to guess
        }

      case DocumentEntity.Type =>
        modification match {
          case EntityModification.Add(_) => // Adding a document is fine
          case EntityModification.Update(uncastEntity) =>
            val e = uncastEntity.asInstanceOf[DocumentEntity]
            require(
              documentToOwners.containsEntry(e.id, user.id),
              s"$user is trying to edit a document (id = ${e.id}) that they don't own",
            )
          case EntityModification.Remove(_) =>
          // Removal by ID is expensive to check and requires the ID, which is very hard to guess
        }

      case DocumentPermissionAndPlacement.Type =>
        modification match {
          case EntityModification.Add(uncastEntity) =>
            val e = uncastEntity.asInstanceOf[DocumentPermissionAndPlacement]
            val state = ownershipState
            val existingOwners = state.documentToOwners.get(e.documentId)
            if (existingOwners.isEmpty) {
              // When creating a new document, only allow adding yourself as owner
              require(
                e.userId == user.id,
                s"$user is trying to add an owner (userId = ${e.userId}) to a document (id = ${e.documentId}) that is " +
                  s"not themselves",
              )
            } else {
              // When sharing an existing document, only existing owners may add another owner
              require(
                existingOwners.contains(user.id),
                s"$user is trying to add an additional owner (userId = ${e.userId}) to a document (id = ${e.documentId}) " +
                  s"that they don't own (owned by userId = $existingOwners)",
              )
              require(
                !existingOwners.contains(e.userId) || state.permissionIdToDocumentId.contains(e.id),
                s"$user is trying to add a duplicate owner (userId = ${e.userId}) to a document (id = ${e.documentId}) " +
                  s"that is already owned by them",
              )
            }

          case EntityModification.Update(uncastEntity) =>
            val e = uncastEntity.asInstanceOf[DocumentPermissionAndPlacement]
            require(
              documentToOwners.containsEntry(e.documentId, user.id),
              s"$user is trying to edit a document (id = ${e.documentId}) that they don't own",
            )
            require(
              e.userId == user.id,
              s"$user is trying to edit a permission for an owner (userId = ${e.userId}) to a document " +
                s"(id = ${e.documentId}) that is not themselves",
            )

          case EntityModification.Remove(entityId) =>
            val state = ownershipState
            state.permissionIdToDocumentId.get(entityId) match {
              case Some(documentId) =>
                require(
                  state.documentToOwners.containsEntry(documentId, user.id),
                  s"$user is trying to remove a permission (id = $entityId) for a document (id = $documentId) " +
                    s"that they don't own",
                )
              case None =>
              // Already removed (idempotent retry)
            }
        }

      case _ => // Do nothing
    }
  }

  override def isAllowedToRead(entity: Entity)(implicit user: User): Boolean = {
    val isDocumentAccesssible = entity match {
      case e: TaskEntity => // Hide document content from unauthorized readers
        documentToOwners.containsEntry(e.documentId, user.id)
      case e: DocumentEntity => // Don't expose document names to unauthorized readers
        documentToOwners.containsEntry(e.id, user.id)
      case _: DocumentPermissionAndPlacement => true // Allow to see sharing relationships of all users
      case _                                 => true
    }

    EntityPermissions.DefaultImpl.isAllowedToRead(entity) && isDocumentAccesssible
  }

  // **************** Private helper methods **************** //
  private def ownershipState: OwnershipState = {
    if (_ownershipState == null) {
      recalculateOwnershipState()
    }
    _ownershipState
  }

  private def documentToOwners: ImmutableMultimap[Long, Long] = ownershipState.documentToOwners

  private def recalculateOwnershipState(): Unit = {
    val ownersBuilder = ImmutableMultimap.builder[Long, Long]()
    val permToDocBuilder = Map.newBuilder[Long, Long]

    for (permission <- entityAccess.newQuerySync[DocumentPermissionAndPlacement]().data()) {
      ownersBuilder.put(permission.documentId, permission.userId)
      permToDocBuilder += (permission.id -> permission.documentId)
    }

    _ownershipState = OwnershipState(
      documentToOwners = ownersBuilder.build,
      permissionIdToDocumentId = permToDocBuilder.result(),
    )
  }

  private case class OwnershipState(
      documentToOwners: ImmutableMultimap[Long, Long],
      permissionIdToDocumentId: Map[Long, Long],
  )

  private object EntityModificationSubscriber extends Subscriber[EntityModificationsWithToken] {
    override def onSubscribe(s: Subscription): Unit = {
      s.request(Long.MaxValue)
    }
    override def onNext(t: EntityModificationsWithToken): Unit = {
      for (modification <- t.modifications) {
        modification.entityType match {
          case DocumentPermissionAndPlacement.Type => recalculateOwnershipState()
          case _                                   => // Do nothing
        }
      }
    }
    override def onError(t: Throwable): Unit = {}
    override def onComplete(): Unit = {}
  }
}
