package app.api

import app.common.testing.TestModule
import app.common.testing.TestObjects._
import app.common.testing.TestUtils
import app.models.access.JvmEntityAccess
import app.models.document.DocumentEntity
import app.models.document.DocumentPermissionAndPlacement
import app.models.user.User
import com.google.inject.Guice
import com.google.inject.Inject
import hydro.common.OrderToken
import hydro.common.testing.FakeClock
import hydro.common.testing.HookedSpecification
import hydro.models.modification.EntityModification
import org.junit.runner.RunWith
import org.specs2.runner.JUnitRunner
import play.api.test.WithApplication

@RunWith(classOf[JUnitRunner])
class AppEntityPermissionsTest extends HookedSpecification {

  @Inject implicit private val entityAccess: JvmEntityAccess = null
  @Inject implicit private val clock: FakeClock = null

  private val userA: User = testUserA
  private val userB: User = testUserB
  private val userC: User = testUserB.copy(
    loginName = "testUserC",
    name = "Test User C",
    idOption = Some(918275L),
  )

  override def before() = {
    Guice.createInjector(new TestModule).injectMembers(this)
  }

  private def createPermissions(): AppEntityPermissions = new AppEntityPermissions()(entityAccess)

  "checkAllowedForWrite(DocumentPermissionAndPlacement)" should {
    "allow adding self to a new document, but reject adding another user" in new WithApplication {
      val permissions = createPermissions()
      val doc = TestUtils.persist(DocumentEntity(name = "New Doc"))

      val addSelf = EntityModification.createAddWithRandomId(
        DocumentPermissionAndPlacement(
          documentId = doc.id,
          userId = userA.id,
          orderToken = OrderToken.middle,
        )
      )
      permissions.checkAllowedForWrite(addSelf)(userA) must not(throwA[IllegalArgumentException])

      val addOther = EntityModification.createAddWithRandomId(
        DocumentPermissionAndPlacement(
          documentId = doc.id,
          userId = userB.id,
          orderToken = OrderToken.middle,
        )
      )
      permissions.checkAllowedForWrite(addOther)(userA) must throwA[IllegalArgumentException]
    }

    "allow an existing owner to share with another user, reject non-owners, and reject duplicates" in
      new WithApplication {
        val permissions = createPermissions()
        val doc = TestUtils.persist(DocumentEntity(name = "Shared Doc"))
        val permA = TestUtils.persist(
          DocumentPermissionAndPlacement(
            documentId = doc.id,
            userId = userA.id,
            orderToken = OrderToken.middle,
          )
        )

        // Owner A can share with B
        val addB = EntityModification.createAddWithRandomId(
          DocumentPermissionAndPlacement(
            documentId = doc.id,
            userId = userB.id,
            orderToken = OrderToken.middle,
          )
        )
        permissions.checkAllowedForWrite(addB)(userA) must not(throwA[IllegalArgumentException])

        // Non-owner C cannot share with self or B
        val addCByC = EntityModification.createAddWithRandomId(
          DocumentPermissionAndPlacement(
            documentId = doc.id,
            userId = userC.id,
            orderToken = OrderToken.middle,
          )
        )
        permissions.checkAllowedForWrite(addCByC)(userC) must throwA[IllegalArgumentException]
        permissions.checkAllowedForWrite(addB)(userC) must throwA[IllegalArgumentException]

        // Persist B's permission; idempotent retry of same Add succeeds, duplicate with new ID is rejected
        entityAccess.persistEntityModifications(addB)(userA)
        permissions.checkAllowedForWrite(addB)(userA) must not(throwA[IllegalArgumentException])
        permissions.checkAllowedForWrite(EntityModification.Add(permA))(userA) must not(
          throwA[IllegalArgumentException]
        )

        val duplicateB = EntityModification.createAddWithRandomId(
          DocumentPermissionAndPlacement(
            documentId = doc.id,
            userId = userB.id,
            orderToken = OrderToken.middle,
          )
        )
        permissions.checkAllowedForWrite(duplicateB)(userA) must throwA[IllegalArgumentException]

        // Co-owner B can also share with C
        permissions.checkAllowedForWrite(addCByC)(userB) must not(throwA[IllegalArgumentException])
      }

    "allow an existing owner to remove self or another owner, reject non-owners, and allow idempotent retries" in
      new WithApplication {
        val permissions = createPermissions()
        val doc = TestUtils.persist(DocumentEntity(name = "Shared Doc"))
        val permA = TestUtils.persist(
          DocumentPermissionAndPlacement(
            documentId = doc.id,
            userId = userA.id,
            orderToken = OrderToken.middle,
          )
        )
        val permB = TestUtils.persist(
          DocumentPermissionAndPlacement(
            documentId = doc.id,
            userId = userB.id,
            orderToken = OrderToken.middle,
          )
        )

        val removeA = EntityModification.createRemove(permA)
        val removeB = EntityModification.createRemove(permB)

        // Non-owner C cannot remove A or B
        permissions.checkAllowedForWrite(removeA)(userC) must throwA[IllegalArgumentException]
        permissions.checkAllowedForWrite(removeB)(userC) must throwA[IllegalArgumentException]

        // Owner A can remove B and self
        permissions.checkAllowedForWrite(removeB)(userA) must not(throwA[IllegalArgumentException])
        permissions.checkAllowedForWrite(removeA)(userA) must not(throwA[IllegalArgumentException])

        // Co-owner B can remove A
        permissions.checkAllowedForWrite(removeA)(userB) must not(throwA[IllegalArgumentException])

        // After B is removed, retrying removeB is allowed (idempotent) while B can no longer remove A
        entityAccess.persistEntityModifications(removeB)(userA)
        permissions.checkAllowedForWrite(removeB)(userA) must not(throwA[IllegalArgumentException])
        permissions.checkAllowedForWrite(removeA)(userB) must throwA[IllegalArgumentException]
      }
  }
}
