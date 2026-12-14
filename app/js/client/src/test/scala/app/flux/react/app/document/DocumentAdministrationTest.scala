package app.flux.react.app.document

import app.common.document.UserDocument
import app.common.testing.TestObjects._
import app.flux.action.AppActions
import app.flux.router.AppPages
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import app.models.user.User
import hydro.common.testing.Awaiter
import hydro.flux.react.uielements.PageHeader
import hydro.flux.stores.UserStore
import japgolly.scalajs.react._
import japgolly.scalajs.react.test.ReactTestUtils
import japgolly.scalajs.react.test.ReactTestUtils.MountedOutput
import japgolly.scalajs.react.test.Simulate
import org.scalajs.dom
import org.scalajs.dom.raw
import utest._

import scala.async.Async.async
import scala.async.Async.await
import scala.collection.immutable.Seq
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

object DocumentAdministrationTest extends TestSuite {

  private def withWindowConfirm(returnValue: Boolean)(body: => Unit): Seq[String] = {
    val originalConfirm = dom.window.asInstanceOf[js.Dynamic].confirm
    var messages = Seq[String]()
    try {
      dom.window.asInstanceOf[js.Dynamic].confirm = { (msg: String) =>
        messages = messages :+ msg
        returnValue
      }
      body
    } finally {
      dom.window.asInstanceOf[js.Dynamic].confirm = originalConfirm
    }
    messages
  }

  override def tests = TestSuite {
    val testModule = new app.common.testing.TestModule
    implicit val entityAccess = testModule.fakeEntityAccess
    implicit val fakeDispatcher = testModule.fakeDispatcher
    implicit val fakeScalaJsApiClient = testModule.fakeScalaJsApiClient
    implicit val fakeClock = testModule.fakeClock
    implicit val fakeI18n = testModule.fakeI18n
    implicit val testUser = testModule.testUser
    implicit val fakeGetInitialDataResponse = testModule.fakeGetInitialDataResponse
    val fakeRouter = testModule.fakeRouterContext
    fakeRouter.setCurrentPage(AppPages.DocumentAdministration)

    val userC: User = testUserB.copy(
      loginName = "testUserC",
      name = "Test User C",
      idOption = Some(918275L),
    )
    val robotUser: User = testUserB.copy(
      loginName = "robot",
      name = "Robot",
      idOption = Some(918276L),
    )

    val doc1 = entityAccess.addWithRandomId(DocumentEntity(name = "Doc 1"))
    val doc2 = entityAccess.addWithRandomId(DocumentEntity(name = "Doc 2"))
    entityAccess.addRemotelyAddedEntities(testUser, testUserB, userC, robotUser)

    // Doc 1 is shared with User B; Doc 2 is shared with both User B and User C
    entityAccess.addWithRandomId(
      DocumentPermissionAndPlacement(documentId = doc1.id, userId = testUser.id, orderToken = orderTokenA)
    )
    entityAccess.addWithRandomId(
      DocumentPermissionAndPlacement(documentId = doc1.id, userId = testUserB.id, orderToken = orderTokenA)
    )
    entityAccess.addWithRandomId(
      DocumentPermissionAndPlacement(documentId = doc2.id, userId = testUser.id, orderToken = orderTokenB)
    )
    entityAccess.addWithRandomId(
      DocumentPermissionAndPlacement(documentId = doc2.id, userId = testUserB.id, orderToken = orderTokenB)
    )
    entityAccess.addWithRandomId(
      DocumentPermissionAndPlacement(documentId = doc2.id, userId = userC.id, orderToken = orderTokenA)
    )

    implicit val allDocumentsStore = testModule.allDocumentsStore
    implicit val userStore = new UserStore()
    implicit val pageHeader = new PageHeader()
    val documentAdministration = new DocumentAdministration()

    "renders Shared with column, badges, and shareable user dropdown excluding current user and robot" - async {
      val mounted: MountedOutput = ReactTestUtils.renderIntoDocument(documentAdministration(fakeRouter))
      val rootElement = mounted.getDOMNode.asElement

      await(
        Awaiter.expectEventually.equal(
          rootElement.querySelectorAll("td.shared-with .shared-user-badge").length,
          3,
        )
      )

      // Header includes "Shared with" i18n key
      val headers = (0 until rootElement.querySelectorAll("th").length).map { i =>
        rootElement.querySelectorAll("th").item(i).textContent.trim
      }
      assert(headers.contains("app.shared-with"))

      val sharedCells = rootElement.querySelectorAll("td.shared-with")
      sharedCells.length ==> 2

      // Row 1 (Doc 1): shared with Test User B only; dropdown contains only Test User C (not self, not B, not robot)
      val row1Cell = sharedCells.item(0).asInstanceOf[raw.Element]
      val row1Badges = (0 until row1Cell.querySelectorAll(".shared-user-badge").length).map { i =>
        row1Cell.querySelectorAll(".shared-user-badge").item(i).textContent.trim
      }
      row1Badges ==> Seq("Test User B")

      val row1DropdownItems = (0 until row1Cell.querySelectorAll(".dropdown-menu li a").length).map { i =>
        row1Cell.querySelectorAll(".dropdown-menu li a").item(i).textContent.trim
      }
      row1DropdownItems ==> Seq("Test User C")
      val row1AddBtn = row1Cell.querySelector("button.dropdown-toggle").asInstanceOf[raw.HTMLButtonElement]
      row1AddBtn.disabled ==> false

      // Row 2 (Doc 2): shared with Test User B and Test User C; dropdown empty and button disabled
      val row2Cell = sharedCells.item(1).asInstanceOf[raw.Element]
      val row2Badges = (0 until row2Cell.querySelectorAll(".shared-user-badge").length).map { i =>
        row2Cell.querySelectorAll(".shared-user-badge").item(i).textContent.trim
      }
      row2Badges ==> Seq("Test User B", "Test User C")
      row2Cell.querySelectorAll(".dropdown-menu li a").length ==> 0
      val row2AddBtn = row2Cell.querySelector("button.dropdown-toggle").asInstanceOf[raw.HTMLButtonElement]
      row2AddBtn.disabled ==> true

      // Clicking Test User C in Row 1's dropdown dispatches ShareDocument
      val addUserCLink = row1Cell.querySelector(".dropdown-menu li a").asInstanceOf[raw.Element]
      Simulate.click(addUserCLink)
      await(
        Awaiter.expectEventually.equal(
          row1Cell.querySelectorAll(".shared-user-badge").length,
          2,
        )
      )
      assert(
        fakeDispatcher.dispatchedActions.contains(
          AppActions.ShareDocument(
            UserDocument(documentId = doc1.id, name = doc1.name, orderToken = orderTokenA),
            userC,
          )
        )
      )

      // Clicking remove on Test User B prompts confirm; cancelling does nothing, confirming unshares
      val removeUserBLink = row1Cell.querySelector(".remove-shared-user").asInstanceOf[raw.Element]
      val cancelledMessages = withWindowConfirm(returnValue = false) {
        Simulate.click(removeUserBLink)
      }
      cancelledMessages.size ==> 1
      assert(cancelledMessages.head.contains("Doc 1") && cancelledMessages.head.contains("Test User B"))
      row1Cell.querySelectorAll(".shared-user-badge").length ==> 2

      val confirmedMessages = withWindowConfirm(returnValue = true) {
        Simulate.click(removeUserBLink)
      }
      confirmedMessages.size ==> 1
      await(
        Awaiter.expectEventually.equal(
          row1Cell.querySelectorAll(".shared-user-badge").length,
          1,
        )
      )
      assert(
        fakeDispatcher.dispatchedActions.contains(
          AppActions.UnshareDocument(
            UserDocument(documentId = doc1.id, name = doc1.name, orderToken = orderTokenA),
            testUserB,
          )
        )
      )

      ReactDOM.unmountComponentAtNode(rootElement.parentNode)
    }
  }
}
