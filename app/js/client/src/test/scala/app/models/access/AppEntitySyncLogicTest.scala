package app.models.access

import app.common.testing.FakeScalaJsApiClient
import app.common.testing.TestObjects._
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import hydro.common.testing.FakeLocalDatabase
import hydro.models.access.DbResultSet
import hydro.models.access.SingletonKey
import hydro.models.modification.EntityModification
import utest._

import scala.async.Async.async
import scala.async.Async.await
import scala.collection.immutable.Seq
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

object AppEntitySyncLogicTest extends TestSuite {

  override def tests = TestSuite {
    implicit val user = testUserA
    implicit val fakeApiClient = new FakeScalaJsApiClient()
    var reloadCount = 0
    val syncLogic = new AppEntitySyncLogic(reloadPage = () => {
      reloadCount += 1
      Future.successful((): Unit)
    })
    val db = new FakeLocalDatabase()

    val doc1 =
      DocumentEntity(name = "Shared Doc", idOption = Some(1001L), lastUpdateTime = testLastUpdateTime)
    val task1 = testTaskEntity.copy(documentId = doc1.id, contentHtml = "Task 1", idOption = Some(2001L))
    val perm1ForA = DocumentPermissionAndPlacement(
      documentId = doc1.id,
      userId = user.id,
      orderToken = orderTokenA,
      idOption = Some(3001L),
      lastUpdateTime = testLastUpdateTime,
    )
    val perm2ForA = perm1ForA.copy(idOption = Some(3002L), orderToken = orderTokenB)
    val permForB = DocumentPermissionAndPlacement(
      documentId = doc1.id,
      userId = testUserB.id,
      orderToken = orderTokenA,
      idOption = Some(3003L),
      lastUpdateTime = testLastUpdateTime,
    )

    "invalidates local database and reloads page when an existing document is shared with current user" - async {
      fakeApiClient.addEntities(doc1)
      fakeApiClient.addEntities(perm1ForA)
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))

      await(syncLogic.handleEntityModificationUpdate(Seq(EntityModification.Add(perm1ForA)), db))

      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("invalidated")
      reloadCount ==> 1
    }

    "does not reload when current user creates a document locally" - async {
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))
      val localCreateMods = Seq(
        EntityModification.Add(doc1),
        EntityModification.Add(perm1ForA),
        EntityModification.Add(task1),
      )

      await(syncLogic.handleEntityModificationUpdate(localCreateMods, db))

      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("1.0")
      reloadCount ==> 0
    }

    "does not reload when an already-known permission for current user is replayed" - async {
      fakeApiClient.addEntities(doc1)
      fakeApiClient.addEntities(perm1ForA)
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))
      await(db.addAll(Seq(perm1ForA)))

      await(syncLogic.handleEntityModificationUpdate(Seq(EntityModification.Add(perm1ForA)), db))

      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("1.0")
      reloadCount ==> 0
    }

    "does not reload when a permission is both added and removed in the same batch" - async {
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))
      val addAndRemoveMods = Seq(
        EntityModification.Add(perm1ForA),
        EntityModification.createRemove(perm1ForA),
      )

      await(syncLogic.handleEntityModificationUpdate(addAndRemoveMods, db))

      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("1.0")
      reloadCount ==> 0
      await(DbResultSet.fromExecutor(db.queryExecutor[DocumentPermissionAndPlacement]()).data()) ==> Seq()
    }

    "does not reload or insert stale permission when replayed Add refers to a permission already removed on server" - async {
      // perm1ForA is absent from both local db and server (was removed earlier)
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))

      await(syncLogic.handleEntityModificationUpdate(Seq(EntityModification.Add(perm1ForA)), db))

      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("1.0")
      reloadCount ==> 0
      await(DbResultSet.fromExecutor(db.queryExecutor[DocumentPermissionAndPlacement]()).data()) ==> Seq()
    }

    "reloads when a document is re-shared with a new permission ID" - async {
      fakeApiClient.addEntities(doc1)
      fakeApiClient.addEntities(perm2ForA)
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))
      await(db.addAll(Seq(doc1)))
      await(db.addAll(Seq(perm1ForA)))

      await(syncLogic.handleEntityModificationUpdate(Seq(EntityModification.createRemove(perm1ForA)), db))
      reloadCount ==> 0

      await(syncLogic.handleEntityModificationUpdate(Seq(EntityModification.Add(perm2ForA)), db))
      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("invalidated")
      reloadCount ==> 1
    }

    "does not reload when permission changes only affect other users" - async {
      fakeApiClient.addEntities(permForB)
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))

      await(syncLogic.handleEntityModificationUpdate(Seq(EntityModification.Add(permForB)), db))

      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("1.0")
      reloadCount ==> 0
    }

    "reloads once on new share, then does not reload when historical modifications are replayed after repopulation" - async {
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))

      // Server has doc1 + perm1ForA (live) but NOT perm2ForA (deleted)
      fakeApiClient.addEntities(doc1)
      fakeApiClient.addEntities(perm1ForA)

      // 1. Live share arrives -> invalidates and reloads once
      await(
        syncLogic.handleEntityModificationUpdate(
          Seq(EntityModification.Add(perm1ForA), EntityModification.Add(perm2ForA)),
          db,
        )
      )
      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("invalidated")
      reloadCount ==> 1

      // 2. Simulate page reload repopulating db from server
      await(db.resetAndInitialize())
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))
      await(syncLogic.populateLocalDatabaseAndGetUpdateToken(db))

      // 3. Server replays the same historical modifications (live perm1ForA + deleted perm2ForA) -> must NOT reload
      await(
        syncLogic.handleEntityModificationUpdate(
          Seq(
            EntityModification.Add(perm1ForA),
            EntityModification.Add(perm2ForA),
            EntityModification.createRemove(perm2ForA),
          ),
          db,
        )
      )
      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("1.0")
      reloadCount ==> 1

      // 4. Even if deleted perm2ForA is replayed WITHOUT its Remove(perm2ForA) -> must NOT reload
      await(
        syncLogic.handleEntityModificationUpdate(
          Seq(EntityModification.Add(perm1ForA), EntityModification.Add(perm2ForA)),
          db,
        )
      )
      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("1.0")
      reloadCount ==> 1
      await(DbResultSet.fromExecutor(db.queryExecutor[DocumentPermissionAndPlacement]()).data()) ==> Seq(
        perm1ForA
      )
    }
  }
}
