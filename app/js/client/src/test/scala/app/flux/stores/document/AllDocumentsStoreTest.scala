package app.flux.stores.document

import app.common.document.UserDocument
import app.common.testing.TestObjects._
import app.flux.action.AppActions
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import hydro.common.OrderToken
import hydro.common.testing.Awaiter
import hydro.models.modification.EntityModification
import utest._

import scala.async.Async.async
import scala.async.Async.await
import scala.collection.immutable.Seq
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

object AllDocumentsStoreTest extends TestSuite {

  override def tests = TestSuite {
    val testModule = new app.common.testing.TestModule
    implicit val entityAccess = testModule.fakeEntityAccess
    implicit val fakeDispatcher = testModule.fakeDispatcher
    implicit val fakeScalaJsApiClient = testModule.fakeScalaJsApiClient
    implicit val fakeClock = testModule.fakeClock
    implicit val testUser = testModule.testUser
    implicit val fakeGetInitialDataResponse = testModule.fakeGetInitialDataResponse

    val userC = testUserB.copy(loginName = "testUserC", name = "Test User C", idOption = Some(918275L))

    val store = new AllDocumentsStore()

    "tracks shared users excluding current user and updates reactively" - async {
      val doc1 = entityAccess.addWithRandomId(DocumentEntity(name = "Doc 1"))
      val doc2 = entityAccess.addWithRandomId(DocumentEntity(name = "Doc 2"))
      val docOtherOnly = entityAccess.addWithRandomId(DocumentEntity(name = "Other Doc"))

      entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(documentId = doc1.id, userId = testUser.id, orderToken = orderTokenA)
      )
      val permDoc1UserB = entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(documentId = doc1.id, userId = testUserB.id, orderToken = orderTokenA)
      )
      entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(documentId = doc2.id, userId = testUser.id, orderToken = orderTokenB)
      )
      entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(
          documentId = docOtherOnly.id,
          userId = testUserB.id,
          orderToken = orderTokenB,
        )
      )

      val state1 = await(store.stateFuture)
      state1.allDocuments.map(_.documentId) ==> Seq(doc1.id, doc2.id)
      state1.maybeDocumentIdToSharedWithUserIds ==> Some(Map(doc1.id -> Set(testUserB.id)))

      // Remote add of userC on doc1 updates state
      entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(documentId = doc1.id, userId = userC.id, orderToken = orderTokenA)
      )
      val state2 = await(store.stateFuture)
      state2.maybeDocumentIdToSharedWithUserIds ==> Some(Map(doc1.id -> Set(testUserB.id, userC.id)))

      // Remote remove of userB on doc1 updates state
      entityAccess.addRemoteModifications(Seq(EntityModification.createRemove(permDoc1UserB)))
      val state3 = await(store.stateFuture)
      state3.maybeDocumentIdToSharedWithUserIds ==> Some(Map(doc1.id -> Set(userC.id)))
    }

    "ShareDocument adds permission after target user's greatest orderToken and ignores duplicates" - async {
      val doc1 = entityAccess.addWithRandomId(DocumentEntity(name = "Doc 1"))
      val docB = entityAccess.addWithRandomId(DocumentEntity(name = "Doc B"))
      entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(documentId = doc1.id, userId = testUser.id, orderToken = orderTokenA)
      )
      entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(documentId = docB.id, userId = testUserB.id, orderToken = orderTokenC)
      )

      val userDoc1 = UserDocument(documentId = doc1.id, name = doc1.name, orderToken = orderTokenA)
      await(fakeDispatcher.dispatch(AppActions.ShareDocument(userDoc1, testUserB)))

      val permsForDoc1AndB = entityAccess
        .newQuerySync[DocumentPermissionAndPlacement]()
        .data()
        .filter(p => p.documentId == doc1.id && p.userId == testUserB.id)
      permsForDoc1AndB.size ==> 1
      assert(permsForDoc1AndB.head.orderToken > orderTokenC)

      val stateAfterShare = await(store.stateFuture)
      stateAfterShare.maybeDocumentIdToSharedWithUserIds ==> Some(Map(doc1.id -> Set(testUserB.id)))

      // Dispatching ShareDocument again is a no-op
      await(fakeDispatcher.dispatch(AppActions.ShareDocument(userDoc1, testUserB)))
      entityAccess
        .newQuerySync[DocumentPermissionAndPlacement]()
        .data()
        .count(p => p.documentId == doc1.id && p.userId == testUserB.id) ==> 1
    }

    "UnshareDocument removes only the target user's permission for that document" - async {
      val doc1 = entityAccess.addWithRandomId(DocumentEntity(name = "Doc 1"))
      val permA = entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(documentId = doc1.id, userId = testUser.id, orderToken = orderTokenA)
      )
      entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(documentId = doc1.id, userId = testUserB.id, orderToken = orderTokenA)
      )
      val permC = entityAccess.addWithRandomId(
        DocumentPermissionAndPlacement(documentId = doc1.id, userId = userC.id, orderToken = orderTokenA)
      )

      val userDoc1 = UserDocument(documentId = doc1.id, name = doc1.name, orderToken = orderTokenA)
      await(fakeDispatcher.dispatch(AppActions.UnshareDocument(userDoc1, testUserB)))

      val remainingPerms = entityAccess
        .newQuerySync[DocumentPermissionAndPlacement]()
        .data()
        .filter(_.documentId == doc1.id)
      remainingPerms.map(_.id).toSet ==> Set(permA.id, permC.id)

      val stateAfterUnshare = await(store.stateFuture)
      stateAfterUnshare.maybeDocumentIdToSharedWithUserIds ==> Some(Map(doc1.id -> Set(userC.id)))
    }
  }
}
