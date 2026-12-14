package app.models.access

import app.common.testing.FakeScalaJsApiClient
import app.common.testing.TestObjects._
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import hydro.common.testing.FakeLocalDatabase
import hydro.models.access.SingletonKey
import hydro.models.modification.EntityModification
import utest._

import scala.async.Async.async
import scala.async.Async.await
import scala.collection.immutable.Seq
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

object AppEntitySyncLogicTest extends TestSuite {

  override def tests = TestSuite {
    implicit val user = testUserA
    implicit val fakeApiClient = new FakeScalaJsApiClient()
    var reloadCount = 0
    val syncLogic = new AppEntitySyncLogic(reloadPage = () => { reloadCount += 1 })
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
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))
      await(db.addAll(Seq(perm1ForA)))

      await(syncLogic.handleEntityModificationUpdate(Seq(EntityModification.Add(perm1ForA)), db))

      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("1.0")
      reloadCount ==> 0
    }

    "reloads when a document is re-shared with a new permission ID" - async {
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
      await(db.setSingletonValue(SingletonKey.VersionKey, "1.0"))

      await(syncLogic.handleEntityModificationUpdate(Seq(EntityModification.Add(permForB)), db))

      await(db.getSingletonValue(SingletonKey.VersionKey)) ==> Some("1.0")
      reloadCount ==> 0
    }
  }
}
