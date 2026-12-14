package app.flux.react.app.document

import app.common.document.UserDocument
import app.flux.action.AppActions
import app.flux.stores.document.AllDocumentsStore
import app.models.user.User
import hydro.common.I18n
import hydro.common.JsLoggingUtils.LogExceptionsCallback
import hydro.common.JsLoggingUtils.logExceptions
import hydro.common.OrderToken
import hydro.flux.action.Dispatcher
import hydro.flux.react.ReactVdomUtils.^^
import hydro.flux.react.uielements.PageHeader
import hydro.flux.react.uielements.Panel
import hydro.flux.react.uielements.Table
import hydro.flux.react.HydroReactComponent
import hydro.flux.react.uielements.Bootstrap
import hydro.flux.react.uielements.Bootstrap.Size
import hydro.flux.react.uielements.Bootstrap.Variant
import hydro.flux.router.RouterContext
import hydro.flux.stores.UserStore
import hydro.models.access.EntityAccess
import japgolly.scalajs.react._
import japgolly.scalajs.react.vdom.PackageBase.VdomAttr
import japgolly.scalajs.react.vdom.html_<^._
import japgolly.scalajs.react.vdom.html_<^.^
import org.scalajs.dom

import scala.collection.immutable.Seq

private[app] final class DocumentAdministration(implicit
    entityAccess: EntityAccess,
    i18n: I18n,
    user: User,
    allDocumentsStore: AllDocumentsStore,
    userStore: UserStore,
    dispatcher: Dispatcher,
    pageHeader: PageHeader,
) extends HydroReactComponent {

  // **************** API ****************//
  def apply(router: RouterContext): VdomElement = {
    component(Props(router))
  }

  // **************** Implementation of HydroReactComponent methods ****************//
  override protected val config = ComponentConfig(backendConstructor = new Backend(_), initialState = State())
    .withStateStoresDependency(
      allDocumentsStore,
      _.copy(
        allDocuments = allDocumentsStore.state.allDocuments,
        maybeDocumentIdToSharedWithUserIds = allDocumentsStore.state.maybeDocumentIdToSharedWithUserIds,
      ),
    )
    .withStateStoresDependency(
      userStore,
      _.copy(maybeAllUsers = userStore.state.map(_.allUsers)),
    )

  // **************** Implementation of HydroReactComponent types ****************//
  protected case class Props(router: RouterContext)
  protected case class State(
      allDocuments: Seq[UserDocument] = Seq(),
      maybeDocumentIdToSharedWithUserIds: Option[Map[Long, Set[Long]]] = None,
      maybeAllUsers: Option[Seq[User]] = None,
      documentIdToNameInput: Map[Long, String] = Map(),
  ) {
    def nameInput(documentEntity: UserDocument): String = {
      if (documentIdToNameInput contains documentEntity.documentId) {
        documentIdToNameInput(documentEntity.documentId)
      } else {
        documentEntity.name
      }
    }

    def isFirst(document: UserDocument): Boolean = allDocuments.headOption == Some(document)
    def isLast(document: UserDocument): Boolean = allDocuments.lastOption == Some(document)

    def withNameInput(document: UserDocument, newNameInputValue: String): State = {
      copy(documentIdToNameInput = documentIdToNameInput + (document.documentId -> newNameInputValue))
    }
  }

  protected class Backend($ : BackendScope[Props, State]) extends BackendBase($) {

    override def render(props: Props, state: State): VdomElement = logExceptions {
      implicit val router = props.router

      <.span(
        pageHeader(router.currentPage),
        Panel(title = i18n("app.all-documents"), lg = 9)(
          <.span(
            Table(
              tableClasses = Seq("table-documents"),
              tableHeaders = Seq(
                <.th(i18n("app.name")),
                <.th(i18n("app.shared-with")),
                <.th(),
              ),
              tableRowDatas = tableRowDatas(state),
            ),
            addButton(state),
          )
        ),
      )
    }

    private def tableRowDatas(implicit state: State): Seq[Table.TableRowData] = {
      for (document <- state.allDocuments) yield {
        Table.TableRowData(
          Seq[VdomElement](
            <.td(
              <.form(
                <.input(
                  ^.tpe := "text",
                  ^.name := s"document-name-${document.documentId}",
                  ^.value := state.nameInput(document),
                  ^^.ifThen(state.nameInput(document) != document.name) {
                    ^.className := "value-has-changed"
                  },
                  ^.autoComplete := "off",
                  ^.onChange ==> { (e: ReactEventFromInput) =>
                    logExceptions {
                      val newString = e.target.value
                      $.modState(_.withNameInput(document, newString))
                    }
                  },
                ),
                " ",
                updateNameButton(document),
              )
            ),
            <.td(
              ^.className := "shared-with",
              sharedWithCell(document),
            ),
            <.td(
              ^.className := "actions-column",
              upDownButtons(document),
              " ",
              deleteButton(document),
            ),
          )
        )
      }
    }

    private def sharedWithCell(document: UserDocument)(implicit state: State): VdomNode = {
      (state.maybeAllUsers, state.maybeDocumentIdToSharedWithUserIds) match {
        case (Some(allUsers), Some(documentIdToSharedWithUserIds)) =>
          val sharedUserIds = documentIdToSharedWithUserIds.getOrElse(document.documentId, Set())
          val sharedUsers = allUsers
            .filter(u => sharedUserIds.contains(u.id))
            .sortBy(_.name.toLowerCase)
          val shareableUsers = allUsers
            .filter(u => u.id != user.id && !sharedUserIds.contains(u.id) && u.loginName != "robot")
            .sortBy(_.name.toLowerCase)

          <.span(
            ^.className := "shared-with-container",
            addSharedUserDropdown(document, shareableUsers),
            sharedUsers.map { otherUser =>
              <.span(
                ^.key := s"shared-user-${otherUser.id}",
                ^.className := "shared-user-badge label label-default",
                otherUser.name,
                <.a(
                  ^.href := "#",
                  ^.className := "remove-shared-user",
                  ^.title := i18n("app.stop-sharing-with-user", otherUser.name),
                  Bootstrap.FontAwesomeIcon("times"),
                  ^.onClick ==> { (e: ReactMouseEvent) =>
                    e.preventDefault()
                    doUnshare(document, otherUser)
                  },
                ),
              )
            }.toVdomArray,
          )
        case _ =>
          EmptyVdom
      }
    }

    private def addSharedUserDropdown(document: UserDocument, shareableUsers: Seq[User]): VdomNode = {
      Bootstrap.ButtonGroup(
        ^^.classes("add-shared-user-dropdown"),
        Bootstrap.Button(Variant.info, Size.sm)(
          ^^.classes("dropdown-toggle"),
          VdomAttr("data-toggle") := "dropdown",
          VdomAttr("aria-haspopup") := "true",
          VdomAttr("aria-expanded") := "false",
          ^.disabled := shareableUsers.isEmpty,
          ^.title := i18n("app.share-with-user"),
          Bootstrap.FontAwesomeIcon("plus"),
          " ",
          Bootstrap.FontAwesomeIcon("caret-down"),
        ),
        <.ul(
          ^.className := "dropdown-menu",
          shareableUsers.map { otherUser =>
            <.li(
              ^.key := s"add-user-${otherUser.id}",
              <.a(
                ^.href := "#",
                otherUser.name,
                ^.onClick ==> { (e: ReactMouseEvent) =>
                  e.preventDefault()
                  doShare(document, otherUser)
                },
              ),
            )
          }.toVdomArray,
        ),
      )
    }

    private def addButton(implicit state: State): VdomNode = {
      Bootstrap.Button(Variant.info, tag = <.a)(
        Bootstrap.FontAwesomeIcon("plus"),
        " ",
        i18n("app.create-new-document"),
        ^.onClick --> doAdd(),
      )
    }

    private def updateNameButton(document: UserDocument)(implicit state: State): VdomNode = {
      Bootstrap.Button(Variant.info, Size.sm, tpe = "submit")(
        ^.disabled := state.nameInput(document) == document.name || state.nameInput(document).isEmpty,
        Bootstrap.FontAwesomeIcon("pencil"),
        ^.onClick ==> { (e: ReactEventFromInput) =>
          e.preventDefault()
          doUpdateName(document, state.nameInput(document))
        },
      )
    }
    private def upDownButtons(document: UserDocument)(implicit state: State): VdomNode = {
      <.span(
        Bootstrap.Button(Variant.info, Size.sm, tag = <.a)(
          ^.disabled := state.isFirst(document),
          Bootstrap.FontAwesomeIcon("arrow-up"),
          ^.onClick --> doUpdateOrderToken(
            document,
            orderTokenBetweenIndices(
              state.allDocuments.indexOf(document) - 2,
              state.allDocuments.indexOf(document) - 1,
            ),
          ),
        ),
        " ",
        Bootstrap.Button(Variant.info, Size.sm, tag = <.a)(
          ^.disabled := state.isLast(document),
          Bootstrap.FontAwesomeIcon("arrow-down"),
          ^.onClick --> doUpdateOrderToken(
            document,
            orderTokenBetweenIndices(
              state.allDocuments.indexOf(document) + 1,
              state.allDocuments.indexOf(document) + 2,
            ),
          ),
        ),
      )
    }

    private def deleteButton(document: UserDocument)(implicit state: State): VdomNode = {
      Bootstrap.Button(Variant.info, Size.sm, tag = <.a)(
        Bootstrap.FontAwesomeIcon("times"),
        ^.onClick --> doDelete(document),
      )
    }

    private def doAdd()(implicit state: State): Callback = LogExceptionsCallback {
      dispatcher.dispatch(
        AppActions.AddEmptyDocument(
          name = i18n("app.untitled-document"),
          orderToken = OrderToken.middleBetween(state.allDocuments.lastOption.map(_.orderToken), None),
        )
      )
    }

    private def doUpdateName(document: UserDocument, newName: String): Callback = LogExceptionsCallback {
      dispatcher.dispatch(AppActions.UpdateDocuments(Seq(document.copy(name = newName))))
    }

    private def doUpdateOrderToken(document: UserDocument, newOrderToken: OrderToken): Callback =
      LogExceptionsCallback {
        dispatcher.dispatch(AppActions.UpdateDocuments(Seq(document.copy(orderToken = newOrderToken))))
      }

    private def doDelete(document: UserDocument): Callback = LogExceptionsCallback {
      if (dom.window.confirm(s"Are you sure you want to delete '${document.name}'")) {
        dispatcher.dispatch(AppActions.RemoveDocument(document))
      }
    }

    private def doShare(document: UserDocument, otherUser: User): Callback = LogExceptionsCallback {
      dispatcher.dispatch(AppActions.ShareDocument(document, otherUser))
    }

    private def doUnshare(document: UserDocument, otherUser: User): Callback = LogExceptionsCallback {
      if (
        dom.window.confirm(
          s"Are you sure you want to stop sharing '${document.name}' with ${otherUser.name}?"
        )
      ) {
        dispatcher.dispatch(AppActions.UnshareDocument(document, otherUser))
      }
    }

    private def orderTokenBetweenIndices(index1: Int, index2: Int)(implicit state: State): OrderToken = {
      def getOption(index: Int): Option[OrderToken] = {
        if (index < 0 || index >= state.allDocuments.size) {
          None
        } else {
          None
          Some(state.allDocuments(index).orderToken)
        }
      }
      OrderToken.middleBetween(getOption(index1), getOption(index2))
    }
  }
}
