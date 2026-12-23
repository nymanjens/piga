package app.flux.react.app.document

import hydro.common.time.LocalDateTime
import hydro.common.time.TimeUtils

import java.lang.Math.abs
import app.common.CaseFormats
import app.flux.react.app.document.TaskEditorUtils.applyCollapsedProperty
import app.flux.react.app.document.TaskEditorUtils.TaskInSeq
import app.flux.react.uielements.DelayedTaskDatePicker
import app.flux.react.uielements.SelectPrompt
import app.flux.router.AppPages
import app.flux.stores.document.AllDocumentsStore
import app.flux.stores.document.DocumentSelectionStore
import app.flux.stores.document.DocumentStore
import app.flux.stores.document.DocumentStoreFactory
import app.flux.stores.GlobalMessagesStore.Message
import app.flux.stores.GlobalMessagesStore
import app.models.document.DelayedTasksHelper
import app.models.document.DelayedTasksHelper.TaskUpdateCreator
import app.models.document.Document
import app.models.document.Document.DetachedCursor
import app.models.document.Document.DetachedSelection
import app.models.document.Document.IndexedCursor
import app.models.document.Document.IndexedSelection
import app.models.document.DocumentEdit
import app.models.document.DocumentEdit.MaskedTaskUpdate
import app.models.document.Task
import app.models.document.TaskIdAndIndex
import app.models.document.TextWithMarkup
import app.models.document.TextWithMarkup.Formatting
import app.models.user.User
import hydro.common.Annotations.visibleForTesting
import hydro.common.DesktopKeyCombination
import hydro.common.DesktopKeyCombination._
import hydro.common.DomNodeUtils
import hydro.common.DomNodeUtils._
import hydro.common.GuavaReplacement.Splitter
import hydro.common.GuavaReplacement.Iterables.getOnlyElement
import hydro.common.I18n
import hydro.common.JsLoggingUtils.logExceptions
import hydro.common.OrderToken
import hydro.common.ScalaUtils.ifThenOption
import hydro.common.time.Clock
import hydro.common.BrowserUtils
import hydro.common.CollectionUtils
import hydro.common.GuavaReplacement
import hydro.common.StringUtils
import hydro.common.time.JavaTimeImplicits._
import hydro.flux.react.HydroReactComponent
import hydro.flux.react.ReactVdomUtils.^^
import hydro.flux.react.uielements.Bootstrap
import hydro.flux.react.uielements.BootstrapTags
import hydro.flux.react.ReactVdomUtils.<<
import hydro.flux.router.RouterContext
import hydro.jsfacades.Bootbox
import hydro.jsfacades.ClipboardPolyfill
import hydro.jsfacades.Mousetrap
import hydro.models.access.EntityAccess
import japgolly.scalajs.react._
import japgolly.scalajs.react.raw.SyntheticEvent
import japgolly.scalajs.react.raw.SyntheticKeyboardEvent
import japgolly.scalajs.react.vdom.PackageBase.VdomAttr
import japgolly.scalajs.react.vdom.html_<^._
import org.scalajs.dom
import org.scalajs.dom.raw.Event
import org.scalajs.dom.raw.HTMLButtonElement
import org.scalajs.dom.raw.HTMLInputElement
import org.scalajs.dom.raw.KeyboardEvent
import org.scalajs.dom.ClipboardEvent
import org.scalajs.dom.raw.DataTransfer

import scala.async.Async.async
import scala.async.Async.await
import scala.collection.immutable.ListMap
import scala.collection.immutable.Seq
import scala.collection.mutable
import scala.concurrent.duration._
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.timers.SetTimeoutHandle
import scala.util.Random

private[document] final class DesktopTaskEditor(implicit
    entityAccess: EntityAccess,
    user: User,
    i18n: I18n,
    clock: Clock,
    documentSelectionStore: DocumentSelectionStore,
    documentStoreFactory: DocumentStoreFactory,
    editHistory: EditHistory,
    allDocumentsStore: AllDocumentsStore,
    globalMessagesStore: GlobalMessagesStore,
) extends HydroReactComponent {

  // **************** API ****************//
  def apply(documentStore: DocumentStore)(implicit router: RouterContext): VdomElement = {
    component(Props(documentStore, router))
  }

  // **************** Implementation of HydroReactComponent methods ****************//
  override protected val config = ComponentConfig(backendConstructor = new Backend(_), initialState = State())
    .withStateStoresDependencyFromProps { props =>
      val store = props.documentStore
      StateStoresDependency(store, _.copyFromStore(store))
    }

  // **************** Implementation of HydroReactComponent types ****************//
  protected case class Props(documentStore: DocumentStore, router: RouterContext)
  protected case class State(
      document: Document = Document.nullInstance,
      pendingTaskIds: Set[Long] = Set(),
      highlightedTaskIdAndIndex: TaskIdAndIndex = TaskIdAndIndex.nullInstance,
      showDatePickerForSelection: Option[IndexedSelection] = None,
  ) {
    def copyFromStore(documentStore: DocumentStore): State =
      copy(
        document = documentStore.state.document,
        pendingTaskIds = documentStore.state.pendingTaskIds,
        highlightedTaskIdAndIndex = highlightedTaskIdAndIndex.inDocument(documentStore.state.document),
      )
  }

  protected class Backend($ : BackendScope[Props, State])
      extends BackendBase($)
      with DidMount
      with WillUnmount
      with DidUpdate {

    private val editorDivRef = Ref[dom.html.Div]
    private val taskListUlRef = Ref[dom.html.UList]
    private var mountedEditorDiv: Option[dom.html.Div] = None
    private var initialSelectionTimeout: Option[SetTimeoutHandle] = None
    private val resizeListener: js.Function1[dom.raw.Event, Unit] = _ => $.forceUpdate.runNow()
    private val beforeInputListener: js.Function1[dom.raw.Event, Unit] = event =>
      logExceptions {
        handleNativeBeforeInput(event)
      }
    private var lastSingletonFormating: SingletonFormating = SingletonFormating(
      cursor = DetachedCursor(task = Task.nullInstance, offsetInTask = 0),
      formatting = Formatting.none,
    )
    private var goToLastEditOffset: Int = 0
    private val duplicateKeypressWorkaroundManager: DuplicateKeypressWorkaroundManager =
      new DuplicateKeypressWorkaroundManager()
    private val taskKeyRemapForReactBugWorkaround: mutable.Map[Long, Long] =
      mutable.Map().withDefault(identity)
    private var ulKeyForReactBugWorkaround: Long = 0
    private val remappedTaskIdsPendingRender: mutable.Set[Long] = mutable.Set()
    private var ulRemapPendingRender: Boolean = false
    private var isComposing: Boolean = false
    private var compositionStartSelection: Option[IndexedSelection] = None
    private var pendingSelectionAfterEdit: Option[IndexedSelection] = None
    private var domRecoveryInProgress: Boolean = false
    private var lastDomRecoveryDocument: Document = null
    private var isWritingToNavigatorClipboard: Boolean = false

    override def didMount(props: Props, state: State): Callback = {
      dom.window.addEventListener("resize", resizeListener)

      mountedEditorDiv = editorDivRef.get.asCallback.runNow()
      mountedEditorDiv.foreach(_.addEventListener("beforeinput", beforeInputListener))

      val selection = documentSelectionStore.getSelection(state.document.id)
      // Add timeout because scroll to view doesn't seem to work immediately after mount
      initialSelectionTimeout = Some(js.timers.setTimeout(20.milliseconds) {
        initialSelectionTimeout = None
        setSelection(selection).runNow()
      })

      // Add global bindings to refocus the editor when focus was lost
      val focusDesktopTaskEditor: js.Function1[KeyboardEvent, Unit] = e => {
        val currentState = $.state.runNow()
        if (currentState.showDatePickerForSelection.isEmpty) {
          e.preventDefault()
          setSelection(documentSelectionStore.getSelection(currentState.document.id)).runNow()
        }
      }
      Mousetrap.bindGlobal("ctrl+p", focusDesktopTaskEditor)
      Mousetrap.bind("ctrl", focusDesktopTaskEditor)
      Mousetrap.bind("shift", focusDesktopTaskEditor)
      Mousetrap.bind("alt", focusDesktopTaskEditor)

      Callback.empty
    }

    override def willUnmount(props: Props, state: State): Callback = {
      dom.window.removeEventListener("resize", resizeListener)
      mountedEditorDiv.foreach(_.removeEventListener("beforeinput", beforeInputListener))
      mountedEditorDiv = None
      initialSelectionTimeout.foreach(js.timers.clearTimeout)
      initialSelectionTimeout = None

      IndexedSelection.tupleFromSelection(dom.window.getSelection()) match {
        case Some(selection) => documentSelectionStore.setSelection(state.document.id, selection)
        case None            =>
      }

      Callback.empty
    }

    override def didUpdate(
        prevProps: Props,
        currentProps: Props,
        prevState: State,
        currentState: State,
    ): Callback = {
      if (prevState.document != currentState.document) {
        val maybeRecoveryCallback =
          if (isComposing) None
          else
            recoverFromDomDesyncIfNeeded(
              prevDocument = prevState.document,
              currentDocument = currentState.document,
              isDialogOpen = currentState.showDatePickerForSelection.isDefined,
            )

        maybeRecoveryCallback match {
          case Some(recoveryCallback) =>
            recoveryCallback
          case None =>
            if (currentState.showDatePickerForSelection.isDefined || pendingSelectionAfterEdit.isDefined) {
              Callback.empty // Don't reset selection during a dialog or while an edit callback will set it
            } else {
              IndexedSelection.tupleFromSelection(dom.window.getSelection()) match {
                case Some(s) if s.seqIndices.contains(currentState.highlightedTaskIdAndIndex.taskIndex) =>
                  // Current selection matches expectation. Nothing needed
                  Callback.empty
                case _ =>
                  // Hack: Fix for bug where selection changes if another instance added a task above the selected
                  // one
                  println("  Warning: Reset selection because it did not match state")
                  setSelection(documentSelectionStore.getSelection(currentState.document.id))
              }
            }
        }
      } else {
        Callback.empty
      }
    }

    override def render(props: Props, state: State): VdomElement = {
      case class RenderedTag(span: VdomElement, style: String)
      def renderTags(tags: Seq[String], seqIndex: Int): Seq[RenderedTag] = tags.zipWithIndex.map {
        case (tag, tagIndex) =>
          val tagId = s"tag-$seqIndex-$tagIndex"
          RenderedTag(
            span = Bootstrap.Label(TaskEditorUtils.toStableBootstrapTagVariant(tag))(
              ^.className := "tag",
              ^.key := tagId,
              ^.id := tagId,
            ),
            style = s"""#$tagId:after {content: "${TaskEditorUtils.maybeHideTagName(tag)}";}""",
          )
      }

      implicit val router = props.router
      val currentUlKey = ulKeyForReactBugWorkaround
      remappedTaskIdsPendingRender.clear()
      ulRemapPendingRender = false
      <.div(
        <.div(
          ^.contentEditable := true,
          ^.className := "desktop-task-editor",
          ^.spellCheck := false,
          VdomAttr("suppressContentEditableWarning") := true,
          ^.onKeyDown ==> handleKeyDown,
          // Fix for multi-press key combinations:
          // When a non-ascii character such as ë is typed on a keyboard with
          // two separate key presses, onKeyDown will have an undefined key but onKeyPress will have the correct value.
          //
          // Since onKeyDown calls preventDefault() for all handled events, it's safe to call it again for onKeyPress
          // as a fall-back.
          ^.onKeyPress ==> handleKeyDown,
          ^.onSelect ==> (_ => updateCursor()),
          ^.onCompositionStart ==> handleCompositionStart,
          ^.onCompositionEnd ==> handleCompositionEnd,
          ^.onInput ==> handleInput,
          ^.onDrop ==> handleDrop,
          ^.onBlur ==> (_ => handleBlur()),
          ^.onPaste ==> handlePaste,
          ^.onCut ==> handleCut,
          ^.onCopy ==> handleCopy,
          ^.style := js.Dictionary("height" -> s"${editorHeightPx}px"),
          <.ul(
            ^.key := s"ul-$currentUlKey",
            applyCollapsedProperty(state.document.tasks).map {
              case TaskInSeq(task, taskIndex, maybeAmountCollapsed, isRoot, isLeaf) =>
                val renderedTags = renderTags(task.tagsIncludingDelayedUntil, seqIndex = taskIndex)
                val collapsedSuffixStyle = maybeAmountCollapsed.map(amountCollapsed =>
                  s"""#teli-$taskIndex:after {content: "  {+ $amountCollapsed}";}"""
                )
                val styleStrings = renderedTags.map(_.style) ++ collapsedSuffixStyle

                (<.li(
                  ^.key := s"li-${taskKeyRemapForReactBugWorkaround(task.id)}",
                  ^.id := s"teli-$taskIndex",
                  ^.style := js.Dictionary("marginLeft" -> s"${task.indentation * 50}px"),
                  ^^.classes(
                    Seq() ++
                      ifThenOption(isRoot)("root") ++
                      ifThenOption(isLeaf)("leaf") ++
                      ifThenOption(
                        task.contentString.isEmpty && task.tagsIncludingDelayedUntil.isEmpty && !state.document
                          .hasChildren(taskIndex)
                      )(
                        "empty-task"
                      ) ++
                      ifThenOption(task.collapsed)("collapsed") ++
                      ifThenOption(task.checked)("checked") ++
                      ifThenOption(state.highlightedTaskIdAndIndex.taskIndex == taskIndex)("highlighted") ++
                      ifThenOption(state.pendingTaskIds contains task.id)("modification-pending") ++
                      ifThenOption(task.lastContentModifierUserId != user.id)("modified-by-other-user")
                  ),
                  VdomAttr("num") := taskIndex,
                  renderedTags.map(_.span).toVdomArray,
                  if (task.contentString.isEmpty) {
                    if (maybeAmountCollapsed.isEmpty) <.br
                    // Wrap <br> in an inline-block span so it does not push the li:after {+ N} suffix onto a
                    // second line, while still providing a caret target for up/down arrow navigation.
                    else <.span(^.className := "empty-collapsed-task-caret", <.br)
                  } else {
                    task.content.toVdomNode
                  },
                ) +: {
                  if (styleStrings.nonEmpty) {
                    Seq(<.styleTag(^.key := s"listyle-$taskIndex", styleStrings.mkString("\n")))
                  } else {
                    Seq()
                  }
                }).toVdomArray
            }.toVdomArray,
          ).withRef(taskListUlRef),
        ).withRef(editorDivRef),
        <<.ifDefined(state.showDatePickerForSelection) { selection =>
          DelayedTaskDatePicker(
            initialDate = state.document.tasks(selection.start.seqIndex).delayedUntil,
            onConfirm = {
              case Some(date) =>
                $.modState(
                  _.copy(showDatePickerForSelection = None),
                  moveTasksToDelayedTasksList(selection, date)(state, props),
                )
              case None =>
                $.modState(
                  _.copy(showDatePickerForSelection = None),
                  moveTasksToTodoUnsortedList(selection)(state, props),
                )
            },
            onCancel = $.modState(_.copy(showDatePickerForSelection = None), setSelection(selection)),
          )
        },
      )
    }

    private def editorHeightPx: Int = {
      val windowHeight = if (dom.window.innerHeight > 0) dom.window.innerHeight else dom.window.screen.height
      Integer.max(windowHeight.toInt - 230, 400)
    }

    private def handleCopy(event: ReactEventFromInput): Callback = {
      if (isWritingToNavigatorClipboard) {
        // Ignore synthetic copy events dispatched by ClipboardPolyfill via document.execCommand("copy"),
        // otherwise this handler runs before clipboard-polyfill's document listener and populates
        // text/html with the current DOM selection (leaking HTML into plain-text-only copies such as
        // Copy as Markdown).
        Callback.empty
      } else {
        $.state.map[Unit] { implicit state =>
          event.preventDefault()

          implicit val document = state.document
          val selection = IndexedSelection.tupleFromSelection(dom.window.getSelection()) getOrElse
            IndexedSelection.nullInstance

          setEventClipboardData(
            event,
            selection = if (selection.isSingleton) selection.includeFullTasks() else selection,
          )
        }
      }
    }

    private def handleCut(event: ReactEventFromInput): Callback =
      $.state flatMap { implicit state =>
        $.props flatMap { implicit props =>
          event.preventDefault()
          if (duplicateKeypressWorkaroundManager.recordAndIsDuplicate(event.nativeEvent, "cut")) {
            Callback.empty
          } else {
            val selection = currentSelectionOrFallback()

            setEventClipboardData(event, selection = selection)

            documentSelectionStore.setSelection(state.document.id, selection)

            replaceSelection(replacement = Replacement.empty, selection)
          }
        }
      }

    private def setEventClipboardData(event: ReactEventFromInput, selection: IndexedSelection)(implicit
        state: State
    ): Unit = {
      val document = state.document

      if (selection.start != selection.end) {
        val ClipboardData(htmlText, plainText) = convertToClipboardData(document, selection)

        event.nativeEvent.asInstanceOf[js.Dynamic].clipboardData.setData("text/html", htmlText)
        event.nativeEvent.asInstanceOf[js.Dynamic].clipboardData.setData("text/plain", plainText)
      }
    }

    private def setNavigatorClipboardData(selection: IndexedSelection)(implicit state: State): Unit = {
      val document = state.document

      if (selection.start != selection.end) {
        val ClipboardData(htmlText, plainText) = convertToClipboardData(document, selection)

        setNavigatorClipboardData(htmlText, plainText)
      }
    }

    /** Sets the given clipboard data. A null or empty value means that MIME type is omitted. */
    private def setNavigatorClipboardData(htmlText: String, plainText: String): Unit = {
      def hasData(s: String): Boolean = s != null && s.nonEmpty
      if (hasData(htmlText) || hasData(plainText)) {
        isWritingToNavigatorClipboard = true
        try {
          if (!hasData(htmlText)) {
            ClipboardPolyfill.writeText(plainText)
          } else {
            val dt = new ClipboardPolyfill.DT()
            dt.setData("text/html", htmlText)
            if (hasData(plainText)) {
              dt.setData("text/plain", plainText)
            }
            ClipboardPolyfill.write(dt)
          }
        } finally {
          isWritingToNavigatorClipboard = false
        }
      }
    }

    private def handlePaste(event: ReactClipboardEventFromInput): Callback =
      $.state flatMap { implicit state =>
        $.props flatMap { implicit props =>
          event.preventDefault()
          if (duplicateKeypressWorkaroundManager.recordAndIsDuplicate(event.nativeEvent, "copy")) {
            Callback.empty
          } else {
            val selection = currentSelectionOrFallback()

            val IndexedSelection(start, end) = selection
            implicit val document = state.document
            val formatting =
              if (lastSingletonFormating.cursor == start.detach) {
                lastSingletonFormating.formatting
              } else {
                document.tasks(start.seqIndex).content.formattingAtCursor(start.offsetInTask)
              }

            documentSelectionStore.setSelection(document.id, selection)

            val clipboardData = ClipboardData.fromEvent(event).trimWhitespace()
            replaceSelection(
              replacement = clipboardStringToReplacement(clipboardData, baseFormatting = formatting),
              selection,
            )
          }
        }
      }

    private def handleCompositionStart(event: ReactEventFromInput): Callback = {
      isComposing = true
      compositionStartSelection = IndexedSelection.tupleFromSelection(dom.window.getSelection())
      Callback.empty
    }

    private def handleCompositionEnd(event: ReactEventFromInput): Callback =
      $.state flatMap { implicit state =>
        $.props flatMap { implicit props =>
          isComposing = false
          implicit val document = state.document
          val rawSelection = compositionStartSelection match {
            case Some(s) => s
            case None    => currentSelectionOrFallback()
          }
          compositionStartSelection = None

          val selection = clampSelectionToDocument(rawSelection, document)

          // The browser natively mutated the DOM inside contentEditable during composition (which may
          // remove <br>, split/detach React's text nodes, or merge <li> elements). Force React to cleanly
          // remount the affected task <li> (or <ul> if multiple tasks were spanned or the <li> was
          // detached from <ul>).
          forceRemountAfterBrowserDomMutation(selection, document)

          val dataRaw = {
            val synthData = event.asInstanceOf[js.Dynamic].data
            if (!js.isUndefined(synthData) && synthData != null) synthData
            else event.nativeEvent.asInstanceOf[js.Dynamic].data
          }
          val data = if (!js.isUndefined(dataRaw) && dataRaw != null) dataRaw.asInstanceOf[String] else ""
          if (data.nonEmpty) {
            val IndexedSelection(start, _) = selection
            val formatting =
              if (lastSingletonFormating.cursor == start.detach) {
                lastSingletonFormating.formatting
              } else {
                document
                  .tasksOption(start.seqIndex)
                  .map(_.content.formattingAtCursor(start.offsetInTask))
                  .getOrElse(Formatting.none)
              }

            documentSelectionStore.setSelection(document.id, selection)

            replaceSelection(
              replacement = Replacement.fromString(data, formatting),
              selectionBeforeEdit = selection,
            )
          } else {
            // Even when composition was cancelled, the browser may have mutated the DOM; force a redraw
            // with the remapped key and restore the selection.
            $.forceUpdate(setSelection(selection))
          }
        }
      }

    private def isFormInputTarget(target: dom.EventTarget): Boolean = {
      if (target == null) {
        false
      } else {
        val rawTagName = target.asInstanceOf[js.Dynamic].tagName
        if (!js.isUndefined(rawTagName) && rawTagName != null) {
          val tagName = rawTagName.asInstanceOf[String].toUpperCase
          tagName == "INPUT" || tagName == "TEXTAREA" || tagName == "SELECT"
        } else {
          false
        }
      }
    }

    private def handleNativeBeforeInput(event: dom.raw.Event): Unit = {
      if (!isFormInputTarget(event.target)) {
        val dynamicEvent = event.asInstanceOf[js.Dynamic]
        val eventIsComposing =
          !js.isUndefined(dynamicEvent.isComposing) && dynamicEvent.isComposing.asInstanceOf[Boolean]
        val inputType =
          if (!js.isUndefined(dynamicEvent.inputType) && dynamicEvent.inputType != null) {
            dynamicEvent.inputType.asInstanceOf[String]
          } else {
            ""
          }
        val isCompositionInput =
          isComposing || eventIsComposing ||
            inputType == "insertCompositionText" ||
            inputType == "deleteCompositionText" ||
            inputType == "insertFromComposition"

        if (!isCompositionInput) {
          event.preventDefault()

          if (inputType == "insertText") {
            val dataRaw = dynamicEvent.data
            val data =
              if (!js.isUndefined(dataRaw) && dataRaw != null) dataRaw.asInstanceOf[String] else ""
            if (data.nonEmpty) {
              insertTextFromBeforeInput(data).runNow()
            }
          }
        }
      }
    }

    private def insertTextFromBeforeInput(data: String): Callback =
      $.state flatMap { implicit state =>
        $.props flatMap { implicit props =>
          val selection = currentSelectionOrFallback()
          val IndexedSelection(start, end) = selection
          implicit val document = state.document
          val formatting =
            if (lastSingletonFormating.cursor == start.detach) {
              lastSingletonFormating.formatting
            } else {
              document.tasks(start.seqIndex).content.formattingAtCursor(start.offsetInTask)
            }

          documentSelectionStore.setSelection(document.id, selection)

          if (data.length == 1) {
            maybeHandleWrappingCharacter(data.charAt(0), selection, formatting) getOrElse replaceSelection(
              replacement = Replacement.fromString(data, formatting),
              IndexedSelection(start, end),
            )
          } else {
            replaceSelection(
              replacement = Replacement.fromString(data, formatting),
              IndexedSelection(start, end),
            )
          }
        }
      }

    private def handleDrop(event: ReactDragEventFromInput): Callback = {
      event.preventDefault()
      Callback.empty
    }

    private def handleBlur(): Callback = {
      isComposing = false
      compositionStartSelection = None
      Callback.empty
    }

    private def handleInput(event: ReactEventFromInput): Callback =
      if (isFormInputTarget(event.target)) {
        Callback.empty
      } else {
        $.state flatMap { implicit state =>
          val dynamicEvent = event.nativeEvent.asInstanceOf[js.Dynamic]
          val eventIsComposing =
            !js.isUndefined(dynamicEvent.isComposing) && dynamicEvent.isComposing.asInstanceOf[Boolean]
          if (isComposing || eventIsComposing) {
            Callback.empty
          } else {
            recoverDomFromUnexpectedBrowserInput()(state)
          }
        }
      }

    private def currentSelectionOrFallback()(implicit state: State): IndexedSelection = {
      IndexedSelection.tupleFromSelection(dom.window.getSelection()) match {
        case Some(s) => s
        case None =>
          renameTaskKeyToWorkAroundReactBug(taskId = state.highlightedTaskIdAndIndex.taskId)
          IndexedSelection.atStartOfTask(state.highlightedTaskIdAndIndex.taskIndex)
      }
    }

    private def clampSelectionToDocument(
        selection: IndexedSelection,
        document: Document,
    ): IndexedSelection = {
      def clampCursor(cursor: IndexedCursor): IndexedCursor = {
        val clampedIndex = Math.max(0, Math.min(cursor.seqIndex, document.tasks.size - 1))
        val maxOffset = document.tasks(clampedIndex).contentString.length
        IndexedCursor(clampedIndex, Math.max(0, Math.min(cursor.offsetInTask, maxOffset)))
      }
      if (document.tasks.isEmpty) {
        IndexedSelection.nullInstance
      } else {
        val start = clampCursor(selection.start)
        val end = clampCursor(selection.end)
        if (start <= end) IndexedSelection(start, end) else IndexedSelection(end, start)
      }
    }

    private def updateCursor(): Callback = {
      IndexedSelection.tupleFromSelection(dom.window.getSelection()) match {
        case Some(selection) =>
          $.modState { state =>
            implicit val document = state.document
            state.copy(highlightedTaskIdAndIndex = TaskIdAndIndex.fromIndexedCursor(selection.end))
          }
        case None => Callback.empty
      }
    }

    private def handleKeyDown(event: SyntheticKeyboardEvent[_]): Callback =
      $.state flatMap { implicit state =>
        $.props flatMap { implicit props =>
          val selection = currentSelectionOrFallback()
          val IndexedSelection(start, end) = selection
          implicit val document = state.document
          val formatting =
            if (lastSingletonFormating.cursor == start.detach) {
              lastSingletonFormating.formatting
            } else {
              document.tasks(start.seqIndex).content.formattingAtCursor(start.offsetInTask)
            }

          documentSelectionStore.setSelection(document.id, selection)

          val keyCombination = DesktopKeyCombination.fromEvent(event)

          //dom.console.log(event.nativeEvent)
          //dom.console.log(s"keyCombination = $keyCombination")

          val isComposingFromEvent = {
            val d = event.nativeEvent.asInstanceOf[js.Dynamic]
            val nativeComposing = !js.isUndefined(d.isComposing) && d.isComposing.asInstanceOf[Boolean]
            val synthKeyCode = event.asInstanceOf[js.Dynamic].keyCode
            val isProcessKeyCode =
              !js.isUndefined(synthKeyCode) && synthKeyCode != null && synthKeyCode.asInstanceOf[Int] == 229
            nativeComposing || isProcessKeyCode
          }

          if (isComposingFromEvent) {
            Callback.empty
          } else {
            keyCombination match {
              case _
                  if duplicateKeypressWorkaroundManager.recordAndIsDuplicate(
                    event.nativeEvent,
                    keyCombination.toString,
                  ) =>
                event.preventDefault()
                Callback.empty
              case _ if keyCombination.meta =>
                // Do nothing when meta key is pressed
                event.preventDefault()
                Callback.empty

              case c @ CharacterKey(_, /*ctrl*/ false, /*shift*/ _, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                maybeHandleWrappingCharacter(
                  c.capitalizedCharacter,
                  selection,
                  formatting,
                ) getOrElse replaceSelection(
                  replacement = Replacement.fromString(c.capitalizedCharacter.toString, formatting),
                  IndexedSelection(start, end),
                )

              case SpecialKey(Enter, /*ctrl*/ false, /*shift*/ _, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                if (keyCombination.shift) {
                  replaceSelection(
                    replacement = Replacement.fromString("\n", formatting),
                    IndexedSelection(start, end),
                  )
                } else {
                  if (
                    selection.isSingleton &&
                    document.tasks(start.seqIndex).collapsed &&
                    start == start.toEndOfTask
                  ) {
                    // Pressing enter at the end of a collapsed task --> skip the children
                    val lastCollapsedIndex = selection.includeChildren(collapsedOnly = true).end.seqIndex
                    replaceSelection(
                      replacement = Replacement.newEmptyTask(
                        indentationRelativeToCurrent = document.tasks(start.seqIndex).indentation
                          - document.tasks(lastCollapsedIndex).indentation
                      ),
                      IndexedSelection.singleton(IndexedCursor.atEndOfTask(lastCollapsedIndex)),
                    )
                  } else if (
                    selection.isSingleton &&
                    start == start.toEndOfTask &&
                    !document.tasks(start.seqIndex).collapsed &&
                    start.seqIndex + 1 < document.tasks.size &&
                    document.tasks(start.seqIndex + 1).indentation > document
                      .tasks(start.seqIndex)
                      .indentation
                  ) {
                    // Pressing enter at the end of a non-collapsed task with children --> extra indentation
                    replaceSelection(
                      replacement = Replacement.newEmptyTask(indentationRelativeToCurrent = 1),
                      IndexedSelection(start, end),
                    )
                  } else {
                    replaceSelection(replacement = Replacement.newEmptyTask(), IndexedSelection(start, end))
                  }
                }

              case SpecialKey(Backspace, /*ctrl*/ _, /*shift*/ _, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                if (start == end) {
                  if (keyCombination.ctrl) {
                    replaceSelection(replacement = Replacement.empty, IndexedSelection(start.minusWord, end))
                  } else {
                    replaceSelection(
                      replacement = Replacement.empty,
                      IndexedSelection(start minusOffsetInSeq 1, end),
                    )
                  }
                } else {
                  replaceSelection(replacement = Replacement.empty, IndexedSelection(start, end))
                }

              // Delete rest of line
              case SpecialKey(Delete, /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                val contentStr = document.tasks(end.seqIndex).contentString
                val targetEnd = contentStr.indexOf('\n', end.offsetInTask) match {
                  case -1               => end.toEndOfTask
                  case nextNewlineIndex => end.copy(offsetInTask = nextNewlineIndex)
                }
                replaceSelection(replacement = Replacement.empty, IndexedSelection(start, targetEnd))

              case SpecialKey(Delete, /*ctrl*/ _, /*shift*/ _, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                if (start == end) {
                  if (keyCombination.ctrl) {
                    replaceSelection(replacement = Replacement.empty, IndexedSelection(start, end.plusWord))
                  } else {
                    replaceSelection(
                      replacement = Replacement.empty,
                      IndexedSelection(start, end plusOffsetInSeq 1),
                    )
                  }
                } else {
                  replaceSelection(replacement = Replacement.empty, IndexedSelection(start, end))
                }

              // Move cursor up/down
              // Note: This is re-implementation of the default behavior only for Firefox because it behaves weirdly with
              // indented tasks (as of early 2020)
              case SpecialKey(ArrowDown, /*ctrl*/ false, /*shift*/ false, /*alt*/ false, /*meta*/ false)
                  if BrowserUtils.isFirefox =>
                event.preventDefault()
                moveCursorVertically(selection, direction = +1)
              case SpecialKey(ArrowUp, /*ctrl*/ false, /*shift*/ false, /*alt*/ false, /*meta*/ false)
                  if BrowserUtils.isFirefox =>
                event.preventDefault()
                moveCursorVertically(selection, direction = -1)

              // Scroll editor up/down
              case SpecialKey(ArrowUp, /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                scrollEditorVertically(direction = -1)
              case SpecialKey(ArrowDown, /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                scrollEditorVertically(direction = +1)

              case SpecialKey(Tab, /*ctrl*/ false, /*shift*/ _, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                val indentIncrease = if (keyCombination.shift) -1 else 1
                // Don't indent children if task is empty
                val updateChildren =
                  !(selection.isSingleton && document.tasks(start.seqIndex).content.isEmpty)
                updateTasksInSelection(selection, updateChildren = updateChildren) { task =>
                  MaskedTaskUpdate.fromFields(
                    task,
                    indentation = zeroIfNegative(task.indentation + indentIncrease),
                  )
                }

              // Go to parent task
              case CharacterKey('p', /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                document.findParentIndex(selection.start.seqIndex) match {
                  case None                 => Callback.empty
                  case Some(parentSeqIndex) => setSelection(IndexedSelection.atStartOfTask(parentSeqIndex))
                }
              // Go to last edit
              case CharacterKey('q', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                goToLastEdit(selection)

              // Copy whole task and its children (shift-copy)
              case CharacterKey('c', /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                setNavigatorClipboardData(selection = selection.includeChildren().includeFullTasks())
                Callback.empty

              // Cut whole task and its children (shift-cut)
              case CharacterKey('x', /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()

                val fullSelection = selection.includeChildren().includeFullTasks()
                setNavigatorClipboardData(selection = fullSelection)
                removeTasks(fullSelection.seqIndices)

              // Copy whole task and its children as Markdown (shift+alt+M)
              case CharacterKey('m', /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                val markdown =
                  convertToMarkdown(document.tasksIn(selection.includeChildren().includeFullTasks()))
                // Only set plain text: Markdown is plain text, and an HTML version would make rich-text paste
                // targets collapse the newlines
                setNavigatorClipboardData(htmlText = null, plainText = markdown)
                Callback.empty

              // Italic
              case CharacterKey('i', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                toggleFormatting(
                  (form, value) => form.copy(italic = value),
                  selection,
                  formattingAtStart = formatting,
                )

              // Bold
              case CharacterKey('b', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                toggleFormatting(
                  (form, value) => form.copy(bold = value),
                  selection,
                  formattingAtStart = formatting,
                )

              // Code font
              case SpecialKey(Backquote, /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) |
                  CharacterKey('`', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                toggleFormatting(
                  (form, value) => form.copy(code = value),
                  selection,
                  formattingAtStart = formatting,
                )

              // Code font (Alt + Shift + 1)
              case CharacterKey(_, /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false)
                  if event.keyCode == 49 =>
                event.preventDefault()
                toggleFormatting(
                  (form, value) => form.copy(code = value),
                  selection,
                  formattingAtStart = formatting,
                )

              // Check (Alt + Shift + 4)
              case CharacterKey(_, /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false)
                  if event.keyCode == 52 =>
                event.preventDefault()
                val newCheckedValue = document.tasksIn(selection).forall(!_.checked)
                updateTasksInSelection(
                  selection,
                  updateChildren = !newCheckedValue,
                  collapseIfChildren = newCheckedValue,
                ) { task =>
                  MaskedTaskUpdate.fromFields(
                    task,
                    checked = newCheckedValue,
                  )
                }

              // Strikethrough (Alt + Shift + 5)
              case CharacterKey(_, /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false)
                  if event.keyCode == 53 =>
                event.preventDefault()
                toggleFormatting(
                  (form, value) => form.copy(strikethrough = value),
                  selection,
                  formattingAtStart = formatting,
                  updateChildrenIfSingleton = strikethroughBeingAdded => !strikethroughBeingAdded,
                  collapseIfChildrenIfSingleton = strikethroughBeingAdded => strikethroughBeingAdded,
                )

              // Mark (Alt + Shift + 3)
              case CharacterKey(_, /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false)
                  if event.keyCode == 51 =>
                event.preventDefault()
                toggleFormatting(
                  (form, value) => form.copy(mark = value),
                  selection,
                  formattingAtStart = formatting,
                )

              // Clear formatting
              case CharacterKey('\\', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                toggleFormatting((form, value) => Formatting.none, selection, formattingAtStart = formatting)

              // Disable underline modifier
              case CharacterKey('u', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                Callback.empty

              // Disable save shortcut
              case CharacterKey('s', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                Callback.empty

              // Undo
              case CharacterKey('z', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                applyHistoryEdit(editHistory.undo())

              // Redo
              case CharacterKey('z', /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                applyHistoryEdit(editHistory.redo())

              // Redo
              case CharacterKey('y', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                applyHistoryEdit(editHistory.redo())

              // Edit link
              case CharacterKey('k', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                editLink(selection)

              // Open link
              case SpecialKey(Enter, /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                getAnyLinkInSelection(selection) match {
                  case Some(link) => dom.window.open(link, "_blank")
                  case None       =>
                }
                Callback.empty

              // Select word
              case CharacterKey('m', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                selectExtendedWordAround(start)

              // Select quoted sentence
              case CharacterKey('m', /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                selectQuotedSentenceAround(start)

              // Select task
              case CharacterKey('j', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                setSelection(IndexedSelection(start.toStartOfTask, start.toEndOfTask))

              // Queue task to be added later
              case CharacterKey('d', /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                queueTaskToBeAddedLater(selection)

              // Delete task
              case CharacterKey('d', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                removeTasks(TaskEditorUtils.indicesToDelete(selection))

              // Duplicate task
              case CharacterKey('b', /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                duplicateTasks(
                  selection.includeChildren(collapsedOnly = true).seqIndices,
                  selectionBeforeEdit = selection,
                )

              // Move tasks up
              case SpecialKey(ArrowUp, /*ctrl*/ false, /*shift*/ false, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                moveTasksInSeq(selection, direction = -1)

              // Move tasks down
              case SpecialKey(ArrowDown, /*ctrl*/ false, /*shift*/ false, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                moveTasksInSeq(selection, direction = +1)

              // Expand tasks
              case CharacterKey('=' | '+', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                updateTasksInSelection(selection, updateChildren = false) { task =>
                  MaskedTaskUpdate.fromFields(task, collapsed = false)
                }

              // Collapse tasks
              case CharacterKey('-', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                if (selection.includeChildren() == selection) {
                  Callback.empty // Don't collapse a task tha has no children
                } else {
                  updateTasksInSelection(selection, updateChildren = false) { task =>
                    MaskedTaskUpdate.fromFields(task, collapsed = true)
                  }
                }

              // Convert to upper case
              case CharacterKey('u', /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                updateCharactersInSelection(selection, _.toUpperCase)

              // Convert to upper case
              case CharacterKey('u', /*ctrl*/ true, /*shift*/ false, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                updateCharactersInSelection(selection, _.toUpperCase)

              // convert to lower case
              case CharacterKey('l', /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                updateCharactersInSelection(selection, _.toLowerCase)

              // convert to lower case
              case CharacterKey('l', /*ctrl*/ true, /*shift*/ false, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                updateCharactersInSelection(selection, _.toLowerCase)

              // convert to CamelCase
              case CharacterKey('l', /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                updateCharactersInSelection(
                  selection,
                  s => CaseFormats.toUpperCamelCase(CaseFormats.tokenize(s)),
                )

              // convert to snake_case
              case CharacterKey('k', /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                updateCharactersInSelection(selection, s => CaseFormats.toSnakeCase(CaseFormats.tokenize(s)))

              // convert to dash-case
              case CharacterKey('h', /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                updateCharactersInSelection(selection, s => CaseFormats.toDashCase(CaseFormats.tokenize(s)))

              // Edit tags
              case CharacterKey('t', /*ctrl*/ false, /*shift*/ true, /*alt*/ true, /*meta*/ false) =>
                event.preventDefault()
                editTagsInTasks(selection)

              // Go to file or chapter
              case CharacterKey('p', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                goToFileOrChapterPrompt(selection)

              // Find next occurrence of selected string
              case CharacterKey('g', /*ctrl*/ true, /*shift*/ false, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                findNextOccurrenceOfSelectedString(selection)
              case CharacterKey('g', /*ctrl*/ true, /*shift*/ true, /*alt*/ false, /*meta*/ false) =>
                event.preventDefault()
                findNextOccurrenceOfSelectedString(selection, backwards = true)

              // Prevent unhandled Enter/Backspace/Delete combinations (e.g. Alt+Backspace, Ctrl+Shift+Enter)
              // from letting the browser natively mutate the contentEditable DOM behind React's back.
              case SpecialKey(Enter | Backspace | Delete, _, _, _, _) =>
                event.preventDefault()
                Callback.empty

              case _ =>
                Callback.empty
            }
          }
        }
      }

    private def applyHistoryEdit(maybeEdit: Option[EditHistory.Edit])(implicit
        props: Props,
        state: State,
    ): Callback =
      maybeEdit match {
        case None => Callback.empty
        case Some(edit) if edit.documentId == state.document.id =>
          val documentStore = props.documentStore
          val oldDocument = state.document
          ensureDomHealthyBeforeEdit(oldDocument, edit.documentEdit)
          documentStore.applyEditWithoutCallingListeners(edit.documentEdit)
          val newDocument = documentStore.state.document
          val selectionAfterEdit = edit.selectionAfterEdit.attachToDocument(newDocument)
          pendingSelectionAfterEdit = Some(selectionAfterEdit)
          $.modState(
            _.copyFromStore(documentStore),
            Callback.empty.flatMap { _ =>
              pendingSelectionAfterEdit = None
              if (domRecoveryInProgress) Callback.empty
              else setSelection(selectionAfterEdit)
            },
          )
        case Some(edit) if edit.documentId != state.document.id =>
          Callback.future {
            async {
              val otherDocumentStore = await(documentStoreFactory.create(edit.documentId))
              otherDocumentStore.applyEditWithoutCallingListeners(edit.documentEdit)
              val newOtherDocument = otherDocumentStore.state.document
              documentSelectionStore.setSelection(
                edit.documentId,
                edit.selectionAfterEdit.attachToDocument(newOtherDocument),
              )
              props.router.setPage(AppPages.TaskList(documentId = edit.documentId))
              Callback.empty
            }
          }
      }

    private def goToLastEdit(selection: IndexedSelection)(implicit
        props: Props,
        state: State,
    ): Callback = {
      implicit val _ = state.document

      // Maybe reset offset
      goToLastEditOffset = {
        val previousLastEdit = editHistory.lastEdit(offset = goToLastEditOffset - 1)
        previousLastEdit match {
          case Some(edit) if edit.selectionAfterEdit == selection.detach =>
            // Do not reset offset
            goToLastEditOffset
          case _ => 0 // Reset offset
        }
      }

      val lastEditInDocument = {
        var candidate: Option[EditHistory.Edit] = None
        do {
          candidate = editHistory.lastEdit(offset = goToLastEditOffset)
          if (candidate.isDefined) {
            goToLastEditOffset += 1
          }
        } while (candidate.isDefined && candidate.get.documentId != state.document.id)
        candidate
      }

      lastEditInDocument match {
        case None       => Callback.empty
        case Some(edit) => setSelection(edit.selectionAfterEdit.attachToDocument(state.document))
      }
    }

    private def replaceSelection(
        replacement: Replacement,
        selectionBeforeEdit: IndexedSelection,
        selectionAfterEditOverride: IndexedSelection = null,
    )(implicit
        state: State,
        props: Props,
    ): Callback = {
      val IndexedSelection(start, end) = selectionBeforeEdit
      implicit val oldDocument = state.document

      val newOrderTokens = {
        val previousTask = oldDocument.tasksOption(start.seqIndex - 1)
        val nextTask = oldDocument.tasksOption(end.seqIndex + 1)
        OrderToken.evenlyDistributedValuesBetween(
          numValues = replacement.parts.length,
          lowerExclusive = previousTask.map(_.orderToken),
          higherExclusive = nextTask.map(_.orderToken),
        )
      }

      val firstTask = oldDocument.tasks(start.seqIndex)
      val taskToUpdate = {
        // This is sometimes changed to the second task because when deleting an empty line above a task
        // (via delete or backspace), the non-empty lines' properties (collapsed, tags, ...) should remain.
        val secondTask =
          if (start.seqIndex < end.seqIndex) Some(oldDocument.tasks(start.seqIndex + 1)) else None
        if (
          firstTask.contentString.isEmpty
          && firstTask.tags.isEmpty
          && secondTask.isDefined
          && secondTask.get.contentString.nonEmpty
          && replacement.parts.size <= 1
        ) {
          secondTask.get
        } else {
          firstTask
        }
      }
      val replacementIndexMatchedToTaskToUpdate = {
        if (
          replacement.parts.size > 1
          && replacement.parts.head.contentString.isEmpty
          && start.offsetInTask == 0
          && firstTask.contentString.nonEmpty
        )
          1
        else 0
      }

      val taskUpdates = mutable.Buffer[MaskedTaskUpdate]()
      val addedTasks = mutable.Buffer[Task]()

      for (((replacementPart, newOrderToken), i) <- (replacement.parts zip newOrderTokens).zipWithIndex)
        yield {
          val replacesWholeTask = start.offsetInTask == 0 && end == end.toEndOfTask
          val mergesMultipleTasks = start.seqIndex < end.seqIndex
          def ifIndexOrEmpty(index: Int)(tags: TextWithMarkup): TextWithMarkup =
            if (i == index) tags else TextWithMarkup.empty
          val newContent = ifIndexOrEmpty(0)(firstTask.content.sub(0, start.offsetInTask)) +
            replacementPart.content +
            ifIndexOrEmpty(replacement.parts.length - 1)(
              oldDocument.tasks(end.seqIndex).content.sub(end.offsetInTask)
            )
          val newIndentation = firstTask.indentation + replacementPart.indentationRelativeToCurrent
          if (i == replacementIndexMatchedToTaskToUpdate) {
            val tasksInSelectionToKeepTags = oldDocument
              .tasksIn(selectionBeforeEdit)
              .filter(t => t == taskToUpdate || t.contentString.nonEmpty)
            val mergedTags = (tasksInSelectionToKeepTags.flatMap(
              _.tags
            ) ++ taskToUpdate.tags ++ replacementPart.tags).distinct
            taskUpdates.append(
              MaskedTaskUpdate.fromFields(
                taskToUpdate,
                content = newContent,
                orderToken = newOrderToken,
                indentation = newIndentation,
                collapsed =
                  if (replacesWholeTask) taskToUpdate.collapsed || replacementPart.collapsed else null,
                checked = if (replacesWholeTask) taskToUpdate.checked || replacementPart.checked else null,
                tags = if (replacesWholeTask || mergesMultipleTasks) mergedTags else null,
              )
            )
          } else {
            addedTasks.append(
              Task.withRandomId(
                content = newContent,
                orderToken = newOrderToken,
                indentation = newIndentation,
                collapsed = replacementPart.collapsed,
                checked = replacementPart.checked,
                delayedUntil = None,
                tags = replacementPart.tags,
              )
            )
          }
        }
      val removedTasks = oldDocument
        .tasksIn(selectionBeforeEdit)
        .filterNot(task => taskUpdates.exists(update => update.taskId == task.id))

      replaceWithHistory(
        edit = DocumentEdit.Reversible(
          removedTasks = removedTasks,
          addedTasks = addedTasks.toVector,
          taskUpdates = taskUpdates.toVector,
        ),
        selectionBeforeEdit = selectionBeforeEdit,
        selectionAfterEdit = Option(selectionAfterEditOverride).getOrElse(
          IndexedSelection.singleton(
            (start proceedNTasks (replacement.parts.length - 1)) plusOffset replacement.parts.last.contentString.length
          )
        ),
        replacementString = replacement.contentString,
      )
    }

    private val wrappingCharacters: Map[Char, Char] =
      Map(
        '{' -> '}',
        '[' -> ']',
        '(' -> ')',
        '"' -> '"',
        '\'' -> '\'',
        '`' -> '`',
      )

    private def maybeHandleWrappingCharacter(
        char: Char,
        selection: IndexedSelection,
        formatting: Formatting,
    )(implicit document: Document, state: State, props: Props): Option[Callback] = {
      val IndexedSelection(start, end) = selection

      if (
        wrappingCharacters.contains(
          char
        ) && start.seqIndex == end.seqIndex && start.offsetInTask != end.offsetInTask
      ) {
        val wrappedContent = document.tasks(start.seqIndex).content.sub(start.offsetInTask, end.offsetInTask)
        val mirrorText = TextWithMarkup.fromUnsanitizedString(
          wrappingCharacters(char).toString,
          formatting = document.tasks(start.seqIndex).content.formattingAtCursor(end.offsetInTask),
        )
        Some(
          replaceSelection(
            replacement = Replacement.create(
              TextWithMarkup.fromUnsanitizedString(char.toString, formatting) + wrappedContent + mirrorText
            ),
            IndexedSelection(start, end),
            selectionAfterEditOverride = IndexedSelection(start.plusOffset(1), end.plusOffset(1)),
          )
        )
      } else {
        None
      }
    }

    private def removeTasks(taskIndices: Range)(implicit state: State, props: Props): Callback = {
      implicit val oldDocument = state.document

      val removedTasks = for (i <- taskIndices) yield oldDocument.tasks(i)
      val addedTasks =
        if (oldDocument.tasks.size > taskIndices.size) Seq()
        else // Removing all tasks in this document --> Replace the last task with an empty task
          Seq(
            Task.withRandomId(
              content = TextWithMarkup.empty,
              orderToken = OrderToken.middle,
              indentation = 0,
              collapsed = false,
              checked = false,
              delayedUntil = None,
              tags = Seq(),
            )
          )

      replaceWithHistory(
        edit = DocumentEdit.Reversible(removedTasks = removedTasks, addedTasks = addedTasks),
        selectionBeforeEdit = IndexedSelection(
          IndexedCursor.atStartOfTask(taskIndices.head),
          IndexedCursor.atEndOfTask(taskIndices.last),
        ),
        selectionAfterEdit = IndexedSelection.singleton(
          IndexedCursor.atStartOfTask(
            if (oldDocument.tasks.size > taskIndices.head + taskIndices.size) taskIndices.head
            else if (taskIndices.head == 0) 0
            else taskIndices.head - 1
          )
        ),
      )
    }

    private def duplicateTasks(taskIndices: Range, selectionBeforeEdit: IndexedSelection)(implicit
        state: State,
        props: Props,
    ): Callback = {
      implicit val oldDocument = state.document

      val newOrderTokens = {
        val taskBefore = oldDocument.tasksOption(taskIndices.last)
        val taskAfter = oldDocument.tasksOption(taskIndices.last + 1)
        OrderToken.evenlyDistributedValuesBetween(
          numValues = taskIndices.size,
          lowerExclusive = taskBefore.map(_.orderToken),
          higherExclusive = taskAfter.map(_.orderToken),
        )
      }
      val addedTasks =
        for ((i, orderToken) <- taskIndices zip newOrderTokens)
          yield {
            val taskToCopy = oldDocument.tasks(i)
            Task.withRandomId(
              content = taskToCopy.content,
              orderToken = orderToken,
              indentation = taskToCopy.indentation,
              collapsed = taskToCopy.collapsed,
              checked = taskToCopy.checked,
              delayedUntil = taskToCopy.delayedUntil,
              tags = taskToCopy.tags,
            )
          }

      replaceWithHistory(
        edit = DocumentEdit.Reversible(addedTasks = addedTasks),
        selectionBeforeEdit = selectionBeforeEdit,
        selectionAfterEdit = IndexedSelection(
          selectionBeforeEdit.start.plusTasks(taskIndices.size),
          selectionBeforeEdit.end.plusTasks(taskIndices.size),
        ),
      )
    }

    private def queueTaskToBeAddedLater(
        selectionBeforeEdit: IndexedSelection
    )(implicit state: State, props: Props): Callback = {
      implicit val document = state.document
      val task = document.tasks(selectionBeforeEdit.start.seqIndex)

      if (task.contentString.trim.isEmpty) {
        Callback {
          globalMessagesStore.showAdHocMessage(
            "Cannot delay an empty task.",
            GlobalMessagesStore.Message.Type.Failure,
          )
        }
      } else {
        createDelayedTasksHelper(document).missingTags() match {
          case Seq() => $.modState(_.copy(showDatePickerForSelection = Some(selectionBeforeEdit)))
          case missingTags =>
            Callback {
              globalMessagesStore.showAdHocMessage(
                s"Missing required tags: ${missingTags.mkString(", ")}",
                GlobalMessagesStore.Message.Type.Failure,
              )
            }
        }
      }
    }

    private def moveTasksToTodoUnsortedList(
        selectionBeforeEdit: IndexedSelection
    )(implicit state: State, props: Props): Callback = {
      implicit val oldDocument = state.document
      val delayedTasksHelper = createDelayedTasksHelper(oldDocument)
      val delayedRootTask = oldDocument.tasks(selectionBeforeEdit.start.seqIndex)
      val taskUpdates = delayedTasksHelper.toTodoUnsorted(rootTasks = Seq(delayedRootTask))

      replaceWithHistory(
        edit = DocumentEdit.Reversible(taskUpdates = taskUpdates),
        selectionBeforeEdit = selectionBeforeEdit,
        selectionAfterEditFunc = newDocument => {
          val seqIndexMovement =
            newDocument.maybeIndexOf(delayedRootTask.id).get - selectionBeforeEdit.start.seqIndex
          IndexedSelection(
            selectionBeforeEdit.start.copy(seqIndex = selectionBeforeEdit.start.seqIndex + seqIndexMovement),
            selectionBeforeEdit.end.copy(seqIndex = selectionBeforeEdit.end.seqIndex + seqIndexMovement),
          )
        },
        replacementString = "",
      )
    }

    private def moveTasksToDelayedTasksList(
        selectionBeforeEdit: IndexedSelection,
        delayedUntil: LocalDateTime,
    )(implicit state: State, props: Props): Callback = {
      implicit val oldDocument = state.document
      val delayedTasksHelper = createDelayedTasksHelper(oldDocument)
      val rootTask = oldDocument.tasks(selectionBeforeEdit.start.seqIndex)
      val taskUpdates = delayedTasksHelper.toDelayedTasks(rootTask, delayedUntil)

      replaceWithHistory(
        edit = DocumentEdit.Reversible(taskUpdates = taskUpdates),
        selectionBeforeEdit = selectionBeforeEdit,
        selectionAfterEditFunc = newDocument => {
          val nextTaskToHighlight = oldDocument.tasksOption(
            selectionBeforeEdit.start.seqIndex + taskUpdates.size
          ) getOrElse oldDocument.tasks(selectionBeforeEdit.start.seqIndex - 1)
          IndexedSelection.atStartOfTask(newDocument.maybeIndexOf(nextTaskToHighlight.id).get)
        },
        replacementString = "",
      )
    }

    private def createDelayedTasksHelper(document: Document): DelayedTasksHelper[Task, MaskedTaskUpdate] =
      DelayedTasksHelper(
        document.tasks,
        taskIndentation = _.indentation,
        taskDelayedUntil = _.delayedUntil,
        taskTags = _.tags,
        taskOrderToken = _.orderToken,
        taskCollapsed = _.collapsed,
        taskUpdateCreator = new TaskUpdateCreator[Task, MaskedTaskUpdate] {
          override def createUpdate(
              task: Task,
              orderToken: OrderToken,
              indentation: Int,
              delayedUntil: Option[LocalDateTime],
              collapsed: Boolean,
          ): MaskedTaskUpdate = MaskedTaskUpdate.fromFields(
            originalTask = task,
            orderToken = orderToken,
            indentation = indentation,
            delayedUntil = delayedUntil,
            collapsed = collapsed,
          )
        },
      )

    private def updateTasksInSelection(
        selection: IndexedSelection,
        updateChildren: Boolean,
        collapseIfChildren: Boolean = false,
    )(
        taskUpdate: Task => MaskedTaskUpdate
    )(implicit state: State, props: Props): Callback = {
      implicit val oldDocument = state.document
      val updateSelection = if (updateChildren) selection.includeChildren() else selection
      val taskUpdates = for (task <- oldDocument.tasksIn(updateSelection)) yield {
        def hasChildren: Boolean = {
          val taskSelection =
            DetachedSelection.singleton(DetachedCursor(task, offsetInTask = 0)).attachToDocument
          taskSelection.includeChildren() != taskSelection
        }

        if (collapseIfChildren && hasChildren) {
          taskUpdate(task).mergedWith(
            MaskedTaskUpdate.fromFields(
              task,
              collapsed = true,
            )
          )
        } else {
          taskUpdate(task)
        }
      }

      replaceWithHistory(
        edit = DocumentEdit.Reversible(taskUpdates = taskUpdates),
        selectionBeforeEdit = selection,
        selectionAfterEdit = selection,
      )
    }

    private def updateCharactersInSelection(
        selection: IndexedSelection,
        characterTransform: String => String,
    )(implicit state: State, props: Props): Callback = {
      implicit val oldDocument = state.document

      val taskUpdates =
        for (task <- oldDocument.tasksIn(selection))
          yield MaskedTaskUpdate.fromFields(
            originalTask = task,
            content = task.content.withTransformedCharacters(
              beginOffset = selection.startOffsetInTask(task),
              endOffset = selection.endOffsetInTask(task),
              characterTransform = characterTransform,
            ),
          )

      // Update selection in case characterTransform changes the String length
      val upatedSelection = {
        val endCursor = selection.`end`
        val endTask = oldDocument.tasks(endCursor.seqIndex)
        val endContent = endTask.content.sub(0, endCursor.offsetInTask)
        val newEndString = characterTransform(endContent.contentString)
        selection.copy(`end` = endCursor.copy(offsetInTask = newEndString.size))
      }

      replaceWithHistory(
        edit = DocumentEdit.Reversible(taskUpdates = taskUpdates),
        selectionBeforeEdit = selection,
        selectionAfterEdit = upatedSelection,
      )
    }

    private def editTagsInTasks(selection: IndexedSelection)(implicit
        state: State,
        props: Props,
    ): Callback = {
      implicit val document = state.document

      def tagsDialog(defaultTags: Seq[String]): Future[Option[Seq[String]]] = async {
        val title = if (defaultTags.isEmpty) "Add tags" else "Edit tags"
        val result = await(
          Bootbox.prompt(title, value = defaultTags.mkString(", "), animate = false, selectValue = true)
        )
        result.map(s => Splitter.on(',').omitEmptyStrings().trimResults().split(s))
      }

      def replaceTags(
          relevantTasks: Seq[Task],
          tagsToRemove: Seq[String],
          tagsToAdd: Seq[String],
      ): Callback = {
        val taskUpdates =
          for (task <- relevantTasks)
            yield MaskedTaskUpdate.fromFields(
              originalTask = task,
              tags = task.tags.filterNot(tagsToRemove contains _) ++ tagsToAdd,
            )
        replaceWithHistory(
          edit = DocumentEdit.Reversible(taskUpdates = taskUpdates.filter(!_.isNoOp)),
          selectionBeforeEdit = selection,
          selectionAfterEdit = selection,
        )
      }

      val relevantTasks: Seq[Task] =
        for {
          i <- selection.seqIndices
          task <- document.visibleTaskOption(i)
        } yield task

      val currentTags: Seq[String] = relevantTasks.map(_.tags).reduce(_ intersect _)

      Callback.future {
        tagsDialog(currentTags) map {
          case Some(newTags) => replaceTags(relevantTasks, currentTags, newTags)
          case None          => setSelection(selection)
        }
      }
    }

    private def goToFileOrChapterPrompt(selection: IndexedSelection)(implicit
        props: Props,
        state: State,
    ): Callback = Callback.future[Unit] {
      case class Choice(documentId: Long, selectionOverride: Option[IndexedSelection], title: String)

      async {
        val optionsIdToName = async {
          val allDocumentStores = await(
            Future.sequence(
              for (document <- allDocumentsStore.state.allDocuments)
                yield documentStoreFactory.create(document.documentId)
            )
          )

          val allChoices = (for (documentStore <- allDocumentStores) yield {
            val document = documentStore.state.document

            val documentChoice =
              Choice(documentId = document.id, selectionOverride = None, title = document.name)
            val chapterChoices = {
              for {
                (task, index) <- document.tasks.zipWithIndex
                tag <- task.tags
                if tag.startsWith("#")
              } yield {
                Choice(
                  documentId = document.id,
                  selectionOverride = Some(IndexedSelection.atStartOfTask(index)),
                  title = s"${document.name} > $tag",
                )
              }
            }

            documentChoice +: chapterChoices
          }).flatten

          ListMap(allChoices.map(c => (c, c.title)): _*)
        }

        val choice = await(
          SelectPrompt.choose(
            title = "Go to file or chapter:",
            optionsIdToName = optionsIdToName,
          )
        )
        choice match {
          case Some(Choice(state.document.id, Some(selectionOverride), _)) =>
            setSelection(selectionOverride)
          case Some(Choice(documentId, selectionOverride, _)) if documentId != state.document.id =>
            if (selectionOverride.isDefined) {
              documentSelectionStore.setSelection(documentId, selectionOverride.get)
            }
            props.router.setPage(AppPages.TaskList(documentId))
            Callback.empty
          case _ =>
            setSelection(selection)
        }
      }
    }

    private def toggleFormatting(
        updateFunc: (Formatting, Boolean) => Formatting,
        selection: IndexedSelection,
        formattingAtStart: Formatting,
        updateChildrenIfSingleton: Boolean => Boolean = _ => false,
        collapseIfChildrenIfSingleton: Boolean => Boolean = _ => false,
    )(implicit state: State, props: Props): Callback = {
      implicit val document = state.document
      val IndexedSelection(start, end) = selection

      def toggleFormattingInternal(start: IndexedCursor, end: IndexedCursor): Callback = {
        def setFormatting(tasks: Seq[Task], value: Boolean): Seq[MaskedTaskUpdate] =
          for (task <- tasks)
            yield MaskedTaskUpdate.fromFields(
              originalTask = task,
              content = task.content.withFormatting(
                beginOffset = if (task == tasks.head) start.offsetInTask else 0,
                endOffset = if (task == tasks.last) end.offsetInTask else task.contentString.length,
                formatting => updateFunc(formatting, value),
              ),
            )

        val oldDocument = state.document

        val taskUpdates = {
          val candidate = setFormatting(oldDocument.tasksIn(selection), value = true)
          if (candidate.forall(_.isNoOp)) {
            setFormatting(oldDocument.tasksIn(selection), value = false)
          } else {
            candidate
          }
        }

        replaceWithHistory(
          edit = DocumentEdit.Reversible(taskUpdates = taskUpdates),
          selectionBeforeEdit = selection,
          selectionAfterEdit = selection,
        )
      }

      if (start == end) {
        val selectedTask = document.tasks(start.seqIndex)
        if (selectedTask.content.nonEmpty) {
          val contentFullTrue = selectedTask.content.withFormatting(
            beginOffset = 0,
            endOffset = selectedTask.contentString.length,
            formatting => updateFunc(formatting, true),
          )
          val newValue = contentFullTrue != selectedTask.content

          updateTasksInSelection(
            selection,
            updateChildren = updateChildrenIfSingleton(newValue),
            collapseIfChildren = collapseIfChildrenIfSingleton(newValue),
          ) { task =>
            MaskedTaskUpdate.fromFields(
              task,
              content = task.content.withFormatting(
                beginOffset = 0,
                endOffset = task.contentString.length,
                formatting => updateFunc(formatting, newValue),
              ),
            )
          }
        } else {
          lastSingletonFormating = SingletonFormating(
            start.detach,
            formatting =
              if (updateFunc(formattingAtStart, true) == formattingAtStart)
                updateFunc(formattingAtStart, false)
              else updateFunc(formattingAtStart, true),
          )
          Callback.empty
        }
      } else {
        toggleFormattingInternal(start, end)
      }
    }

    private def editLink(originalSelection: IndexedSelection)(implicit
        state: State,
        props: Props,
    ): Callback = {
      implicit val oldDocument = state.document

      def expandSelection(selection: IndexedSelection): IndexedSelection = {
        def expand(link: String, cursor: IndexedCursor, direction: Int): IndexedCursor = {
          val content = oldDocument.tasks(cursor.seqIndex).content
          cursor.offsetInTask match {
            case 0 if direction < 0                                                => cursor
            case offset if offset == content.contentString.length && direction > 0 => cursor
            case offset =>
              val nextChar =
                if (direction == -1) content.sub(offset - 1, offset) else content.sub(offset, offset + 1)
              if (nextChar.anyLink == Some(link)) {
                expand(link, cursor plusOffset direction, direction)
              } else {
                cursor
              }
          }
        }

        val IndexedSelection(start, end) = selection
        getAnyLinkInSelection(selection) match {
          case Some(link) if selection.isSingleton =>
            IndexedSelection(expand(link, start, -1), expand(link, end, 1))
          case None if selection.isSingleton =>
            IndexedSelection(start.toStartOfTask, start.toEndOfTask)
          case _ => selection
        }
      }

      def newLinkFromDialog(defaultValue: Option[String]): Future[Option[String]] = {
        val title = if (defaultValue.isEmpty) "Add link" else "Edit link"
        val linkFuture =
          Bootbox.prompt(title, value = defaultValue getOrElse "", animate = false, selectValue = true)

        val promptInput =
          dom.document.getElementsByClassName("bootbox-input-text").apply(0).asInstanceOf[HTMLInputElement]
        promptInput.onpaste = event => {
          event.preventDefault()
          promptInput.value = ClipboardData.fromEvent(event).trimWhitespace().plainText
          dom.document
            .getElementsByClassName("bootbox-accept")
            .apply(0)
            .asInstanceOf[HTMLButtonElement]
            .click()
        }

        linkFuture
      }

      def editLinkInternal(selection: IndexedSelection, newLink: Option[String]): Callback = {
        val taskUpdates =
          for (task <- oldDocument.tasksIn(selection))
            yield MaskedTaskUpdate.fromFields(
              originalTask = task,
              content = task.content
                .withFormatting(
                  beginOffset = selection.startOffsetInTask(task),
                  endOffset = selection.endOffsetInTask(task),
                  updateFunc = _.copy(link = newLink),
                ),
            )

        replaceWithHistory(
          edit = DocumentEdit.Reversible(taskUpdates = taskUpdates),
          selectionBeforeEdit = originalSelection,
          selectionAfterEdit = selection,
        )
      }

      expandSelection(originalSelection) match {
        case s if s.isSingleton => Callback.empty
        case expandedSelection =>
          Callback.future {
            newLinkFromDialog(getAnyLinkInSelection(originalSelection)) map {
              case None     => setSelection(originalSelection)
              case Some("") => editLinkInternal(expandedSelection, None)
              case Some(newLink) if !newLink.contains("://") =>
                Future {
                  globalMessagesStore.showAdHocMessage(
                    f"Not a valid link because it does not contain '://': $newLink",
                    Message.Type.Failure,
                  )
                }
                setSelection(originalSelection)
              case Some(newLink)
                  if StringUtils.containsSpecialCharacters(
                    newLink,
                    newlinesAreSpecial = true,
                    nonLatin1AreSpecial = true,
                  ) =>
                val escapedLink = StringUtils
                  .toStringWithSpecializedCharactersEscaped(
                    newLink,
                    escapeNewlines = true,
                    escapeNonLatin1 = true,
                  )
                Future {
                  globalMessagesStore.showAdHocMessage(
                    f"Not a valid link because it contains special (probably weird unicode) characters: $escapedLink",
                    Message.Type.Failure,
                  )
                }
                setSelection(originalSelection)
              case Some(newLink) =>
                editLinkInternal(expandedSelection, Some(newLink)) >> {
                  // When adding a link, the selection may have been expanded from a singleton. It can be annoying when
                  // working with links if the whole line is then selected.
                  setSelection(originalSelection)
                }
            }
          }
      }
    }

    private def moveCursorVertically(
        selectionBeforeEdit: IndexedSelection,
        direction: Int,
    )(implicit state: State): Callback = {
      implicit val document = state.document
      val selectionWithChildren = selectionBeforeEdit
      val IndexedSelection(start, end) = selectionWithChildren

      val newTaskIndex = {
        val currentEdgeIndex = if (direction < 0) start.seqIndex else end.seqIndex
        var indexCandidate = currentEdgeIndex + direction
        def indexIsVisible(i: Int) =
          document
            .visibleTaskOption(i, minExpandedIndentation = document.tasks(currentEdgeIndex).indentation - 1)
            .isDefined
        while ((document.tasks.indices contains indexCandidate) && !indexIsVisible(indexCandidate)) {
          indexCandidate += direction
        }
        indexCandidate
      }

      if (document.tasks.indices contains newTaskIndex) {
        setSelection(IndexedSelection.atStartOfTask(newTaskIndex))
      } else {
        Callback.empty
      }
    }

    private def scrollEditorVertically(direction: Int): Callback = Callback {
      val editor =
        dom.document.getElementsByClassName("desktop-task-editor").apply(0).asInstanceOf[dom.raw.Element]
      editor.scrollTop = editor.scrollTop + (40 * direction)
    }

    private def moveTasksInSeq(
        selectionBeforeEdit: IndexedSelection,
        direction: Int,
    )(implicit state: State, props: Props): Callback = {
      implicit val oldDocument = state.document
      val selectionWithChildren = selectionBeforeEdit.includeChildren()
      val IndexedSelection(start, end) = selectionWithChildren

      val seqIndexMovement = {
        val indexThatIsHoppedOver = if (direction < 0) start.seqIndex - 1 else end.seqIndex + 1
        oldDocument.familyTreeRange(
          anyMemberSeqIndex = indexThatIsHoppedOver,
          rootParentIndentation =
            selectionWithChildren.seqIndices.map(i => oldDocument.tasks(i).indentation).min,
        ) match {
          case None                    => direction * 1
          case Some(adjacentTaskRange) => direction * adjacentTaskRange.numberOfTasks
        }
      }

      val (task1, task2) =
        if (seqIndexMovement < 0)
          (
            oldDocument.tasksOption(start.seqIndex + seqIndexMovement - 1),
            oldDocument.tasksOption(start.seqIndex + seqIndexMovement),
          )
        else
          (
            oldDocument.tasksOption(end.seqIndex + seqIndexMovement),
            oldDocument.tasksOption(end.seqIndex + seqIndexMovement + 1),
          )

      if (task1.isEmpty && task2.isEmpty) {
        Callback.empty
      } else {
        val newOrderTokens = {
          OrderToken.evenlyDistributedValuesBetween(
            numValues = selectionWithChildren.seqIndices.length,
            lowerExclusive = task1.map(_.orderToken),
            higherExclusive = task2.map(_.orderToken),
          )
        }

        val taskUpdates =
          for ((oldTask, newOrderToken) <- oldDocument.tasksIn(selectionWithChildren) zip newOrderTokens)
            yield MaskedTaskUpdate.fromFields(originalTask = oldTask, orderToken = newOrderToken)

        replaceWithHistory(
          edit = DocumentEdit.Reversible(taskUpdates = taskUpdates),
          selectionBeforeEdit = selectionBeforeEdit,
          selectionAfterEdit = IndexedSelection(
            selectionBeforeEdit.start.copy(seqIndex = selectionBeforeEdit.start.seqIndex + seqIndexMovement),
            selectionBeforeEdit.end.copy(seqIndex = selectionBeforeEdit.end.seqIndex + seqIndexMovement),
          ),
        )
      }
    }

    private def selectExtendedWordAround(cursor: IndexedCursor)(implicit state: State): Callback = {
      selectAroundCursorUntilChars(cursor, " \f\n\r\t\u00A0\u2028\u2029$()'\"`")
    }

    private def selectQuotedSentenceAround(cursor: IndexedCursor)(implicit state: State): Callback = {
      val selectedLineInTask = {
        val taskContent = state.document.tasks(cursor.seqIndex).content
        val beforeCursor = taskContent.sub(0, cursor.offsetInTask).splitByNewlines().last
        val afterCursor = taskContent.sub(cursor.offsetInTask).splitByNewlines().head
        (beforeCursor + afterCursor).contentString
      }

      val validChars = mutable.Buffer('\n')
      if (selectedLineInTask.count(_ == '"') >= 2) {
        validChars.append('"')
      }
      if (selectedLineInTask.count(_ == '\'') >= 2) {
        validChars.append('\'')
      }
      if (selectedLineInTask.count(_ == '`') >= 2) {
        validChars.append('`')
      }
      if (selectedLineInTask.count(_ == '>') >= 1 && selectedLineInTask.count(_ == '<') >= 1) {
        validChars.append('<', '>')
      }

      if (validChars.length > 1) {
        selectAroundCursorUntilChars(cursor, validChars.mkString)
      } else {
        selectAroundCursorUntilChars(cursor, "`'\"\n<>")
      }
    }

    private def selectAroundCursorUntilChars(cursor: IndexedCursor, chars: String)(implicit
        state: State
    ): Callback = {
      val document = state.document
      val taskContent = document.tasks(cursor.seqIndex).contentString

      def moveOffset(offsetInTask: Int, step: Int): Int = {
        val nextOffset = offsetInTask + step
        if (nextOffset < 0 || nextOffset > taskContent.length) {
          offsetInTask
        } else {
          val currentChar = if (step > 0) taskContent.charAt(offsetInTask) else taskContent.charAt(nextOffset)
          currentChar match {
            case c if chars.contains(c) => offsetInTask
            case _                      => moveOffset(nextOffset, step)
          }
        }
      }

      val newStartOffset = moveOffset(cursor.offsetInTask, step = -1)
      val newEndOffset = moveOffset(cursor.offsetInTask, step = +1)
      setSelection(
        IndexedSelection(cursor.copy(offsetInTask = newStartOffset), cursor.copy(offsetInTask = newEndOffset))
      )
    }

    private def replaceWithHistory(
        edit: DocumentEdit.Reversible,
        selectionBeforeEdit: IndexedSelection,
        selectionAfterEdit: IndexedSelection,
        replacementString: String = "",
    )(implicit state: State, props: Props): Callback = replaceWithHistory(
      edit = edit,
      selectionBeforeEdit = selectionBeforeEdit,
      selectionAfterEditFunc = _ => selectionAfterEdit,
      replacementString = replacementString,
    )

    private def replaceWithHistory(
        edit: DocumentEdit.Reversible,
        selectionBeforeEdit: IndexedSelection,
        selectionAfterEditFunc: Document => IndexedSelection,
        replacementString: String,
    )(implicit state: State, props: Props): Callback = {
      val documentStore = props.documentStore
      val oldDocument = state.document
      ensureDomHealthyBeforeEdit(oldDocument, edit)
      documentStore.applyEditWithoutCallingListeners(edit)
      val newDocument = documentStore.state.document
      val selectionAfterEdit = selectionAfterEditFunc(newDocument)
      pendingSelectionAfterEdit = Some(selectionAfterEdit)

      $.modState(
        _.copyFromStore(documentStore),
        Callback.empty.flatMap { _ =>
          pendingSelectionAfterEdit = None
          editHistory.addEdit(
            documentId = state.document.id,
            documentEdit = edit,
            selectionBeforeEdit = selectionBeforeEdit.detach(oldDocument),
            selectionAfterEdit = selectionAfterEdit.detach(newDocument),
            replacementString = replacementString,
          )
          if (domRecoveryInProgress) Callback.empty
          else setSelection(selectionAfterEdit)
        },
      )
    }

    /**
     * React bug workaround: Sometimes, a <li> element is broken (e.g., because the browser mutated
     * contentEditable DOM nodes behind React's back, detaching React's Text/<br> nodes): React keeps
     * updating the detached node silently while the visible <li> contents stop updating.
     *
     * Remapping the task's key forces React to unmount the broken <li> (via ul.removeChild(li), without
     * touching its mutated children) and mount a fresh one.
     */
    private def renameTaskKeyToWorkAroundReactBug(taskId: Long): Unit = {
      taskKeyRemapForReactBugWorkaround.put(taskId, abs(Random.nextLong))
      remappedTaskIdsPendingRender += taskId
    }

    /**
     * Forces React to replace the entire <ul> (via div.removeChild(ul)) when one or more <li> elements
     * themselves were removed or detached from <ul> by browser-native contentEditable edits.
     */
    private def remapUlKeyToWorkAroundReactBug(): Unit = {
      ulKeyForReactBugWorkaround += 1
      ulRemapPendingRender = true
    }

    private def forceRemountAfterBrowserDomMutation(
        affectedSelection: IndexedSelection,
        document: Document,
    ): Unit = {
      val maybeUl = taskListUlRef.get.asCallback.runNow()
      if (affectedSelection.start.seqIndex != affectedSelection.end.seqIndex) {
        // Multi-task browser mutations can merge or remove <li> elements directly inside <ul>
        remapUlKeyToWorkAroundReactBug()
      } else {
        val taskIndex = affectedSelection.start.seqIndex
        document.tasksOption(taskIndex) match {
          case Some(task) =>
            maybeUl match {
              case Some(ul) if findTaskElementInUl(ul, taskIndex).isEmpty =>
                remapUlKeyToWorkAroundReactBug()
              case _ =>
                renameTaskKeyToWorkAroundReactBug(task.id)
            }
          case None =>
            remapUlKeyToWorkAroundReactBug()
        }
      }
    }

    private def ensureDomHealthyBeforeEdit(
        oldDocument: Document,
        edit: DocumentEdit.Reversible,
    ): Unit = {
      if (!ulRemapPendingRender) {
        taskListUlRef.get.asCallback.runNow().foreach { ul =>
          val affectedTasksWithHint: Seq[(Long, OrderToken)] =
            edit.removedTasks.map(t => (t.id, t.orderToken)) ++
              edit.taskUpdates.map(u => (u.taskId, u.originalOrderToken))

          var needsUlRemount = false
          for ((taskId, orderTokenHint) <- affectedTasksWithHint if !needsUlRemount) {
            for {
              oldIndex <- oldDocument.maybeIndexOf(taskId, orderTokenHint = orderTokenHint)
              oldTask <- oldDocument.visibleTaskOption(oldIndex)
            } {
              findTaskElementInUl(ul, oldIndex) match {
                case None =>
                  needsUlRemount = true
                case Some(taskElement) =>
                  if (
                    !remappedTaskIdsPendingRender.contains(taskId) &&
                    !isTaskElementInSync(taskElement, oldTask, Some(ul))
                  ) {
                    dom.console.log(
                      s"  Warning: Detected DOM desync before edit on task $taskId (index $oldIndex); remapping task key"
                    )
                    renameTaskKeyToWorkAroundReactBug(taskId)
                  }
              }
            }
          }
          if (needsUlRemount) {
            dom.console.log("  Warning: Detected missing/detached <li> before edit; remapping <ul> key")
            remapUlKeyToWorkAroundReactBug()
          }
        }
      }
    }

    private def recoverFromDomDesyncIfNeeded(
        prevDocument: Document,
        currentDocument: Document,
        isDialogOpen: Boolean,
    ): Option[Callback] = {
      if (lastDomRecoveryDocument eq currentDocument) {
        None
      } else {
        taskListUlRef.get.asCallback.runNow().flatMap { ul =>
          val changedVisibleTasks = findChangedVisibleTasks(prevDocument, currentDocument)

          var needsUlRemount = false
          val brokenTaskIds = mutable.Buffer[Long]()

          for ((task, taskIndex) <- changedVisibleTasks if !needsUlRemount) {
            findTaskElementInUl(ul, taskIndex) match {
              case None =>
                needsUlRemount = true
              case Some(taskElement) =>
                if (!isTaskElementInSync(taskElement, task, Some(ul))) {
                  brokenTaskIds.append(task.id)
                }
            }
          }

          if (needsUlRemount || brokenTaskIds.nonEmpty) {
            lastDomRecoveryDocument = currentDocument
            if (needsUlRemount) {
              dom.console.log("  Warning: Detected missing/detached <li> after render; forcing <ul> redraw")
              remapUlKeyToWorkAroundReactBug()
            } else {
              dom.console.log(
                s"  Warning: Detected DOM desync after render for tasks ${brokenTaskIds.mkString(", ")}; forcing redraw"
              )
              brokenTaskIds.foreach(renameTaskKeyToWorkAroundReactBug)
            }

            val selectionToRestore = pendingSelectionAfterEdit orElse
              IndexedSelection.tupleFromSelection(dom.window.getSelection()) getOrElse
              documentSelectionStore.getSelection(currentDocument.id)

            domRecoveryInProgress = true
            Some(
              $.forceUpdate(
                Callback {
                  domRecoveryInProgress = false
                } >> (if (isDialogOpen) Callback.empty
                      else setSelection(selectionToRestore))
              )
            )
          } else {
            None
          }
        }
      }
    }

    private def recoverDomFromUnexpectedBrowserInput()(implicit state: State): Callback = {
      taskListUlRef.get.asCallback.runNow() match {
        case None => Callback.empty
        case Some(ul) =>
          val document = state.document
          val selectionFromDom = IndexedSelection.tupleFromSelection(dom.window.getSelection())
          val candidateIndices = (
            selectionFromDom.toSeq.flatMap(_.seqIndices) :+ state.highlightedTaskIdAndIndex.taskIndex
          ).distinct

          var needsUlRemount = false
          val brokenTaskIds = mutable.Buffer[Long]()

          for (taskIndex <- candidateIndices if !needsUlRemount) {
            document.visibleTaskOption(taskIndex).foreach { task =>
              findTaskElementInUl(ul, taskIndex) match {
                case None =>
                  needsUlRemount = true
                case Some(taskElement) =>
                  if (!isTaskElementInSync(taskElement, task, Some(ul))) {
                    brokenTaskIds.append(task.id)
                  }
              }
            }
          }

          if (needsUlRemount || brokenTaskIds.nonEmpty) {
            if (needsUlRemount) {
              dom.console.log("  Warning: Unexpected browser input detached <li>; forcing <ul> redraw")
              remapUlKeyToWorkAroundReactBug()
            } else {
              dom.console.log(
                s"  Warning: Unexpected browser input mutated tasks ${brokenTaskIds.mkString(", ")}; forcing redraw"
              )
              brokenTaskIds.foreach(renameTaskKeyToWorkAroundReactBug)
            }

            val selectionToRestore = clampSelectionToDocument(
              selectionFromDom getOrElse
                IndexedSelection.atStartOfTask(state.highlightedTaskIdAndIndex.taskIndex),
              document,
            )
            $.forceUpdate(setSelection(selectionToRestore))
          } else {
            Callback.empty
          }
      }
    }

    private def findChangedVisibleTasks(
        prevDocument: Document,
        currentDocument: Document,
    ): Seq[(Task, Int)] = {
      val prevTasks = prevDocument.tasks
      val currTasks = currentDocument.tasks
      if (prevTasks.size == currTasks.size) {
        val result = mutable.Buffer[(Task, Int)]()
        var i = 0
        while (i < currTasks.size) {
          val currTask = currTasks(i)
          if (currTask ne prevTasks(i)) {
            if (currentDocument.visibleTaskOption(i).isDefined) {
              result.append((currTask, i))
            }
          }
          i += 1
        }
        result.toVector
      } else {
        val prevTasksById = prevTasks.map(t => t.id -> t).toMap
        applyCollapsedProperty(currTasks).collect {
          case TaskInSeq(task, taskIndex, _, _, _) if prevTasksById.get(task.id).forall(_ ne task) =>
            (task, taskIndex)
        }.toVector
      }
    }

    private def findTaskElementInUl(ul: dom.raw.Element, seqIndex: Int): Option[dom.raw.Element] = {
      val id = s"teli-$seqIndex"
      Option(dom.document.getElementById(id)) match {
        case Some(el) if el.parentNode == ul => Some(el)
        case _                               => Option(ul.querySelector(s"#$id")).filter(_.parentNode == ul)
      }
    }

    private def setSelection(selection: IndexedSelection): Callback = $.state.map[Unit] { state =>
      implicit val document = state.document
      def mapToNonCollapsedCursor(cursor: IndexedCursor): Option[IndexedCursor] = {
        if (maybeGetTaskElement(cursor).isDefined) {
          Some(cursor)
        } else {
          (0 until cursor.seqIndex).reverse
            .map(IndexedCursor.atEndOfTask)
            .find(maybeGetTaskElement(_).isDefined)
        }
      }

      for {
        start <- mapToNonCollapsedCursor(selection.start)
        end <- mapToNonCollapsedCursor(selection.end)
      } {
        val resultRange = dom.document.createRange()
        findCursorInDom(getTaskElement(start), start.offsetInTask)(resultRange.setStart)
        findCursorInDom(getTaskElement(end), end.offsetInTask)(resultRange.setEnd)

        val windowSelection = dom.window.getSelection()
        windowSelection.removeAllRanges()
        windowSelection.addRange(resultRange)

        if (!elementIsFullyInView(getTaskElement(end))) {
          getTaskElement(end)
            .asInstanceOf[js.Dynamic]
            .scrollIntoView(js.Dynamic.literal(behavior = "instant", block = "nearest", inline = "nearest"))
        }
      }
    }

    private def findNextOccurrenceOfSelectedString(selection: IndexedSelection, backwards: Boolean = false)(
        implicit state: State
    ): Callback = {
      def windowFind(
          string: String,
          caseSensitive: Boolean = false,
          backwards: Boolean = false,
          wrapAround: Boolean = false,
      ): Unit = {
        dom.window.asInstanceOf[js.Dynamic].find(string, caseSensitive, backwards, wrapAround)
      }

      if (!selection.isSingleton) {
        val document = state.document
        val selectedText = convertToClipboardData(document, selection).plainText
        windowFind(selectedText, backwards = backwards, wrapAround = true)
      }

      Callback.empty
    }
  }

  // **************** Helper classes and methods **************** //
  @visibleForTesting private[document] def expectedDomText(task: Task): String = {
    if (task.contentString.isEmpty) ""
    else task.content.renderedTextString
  }

  @visibleForTesting private[document] def isTaskElementInSync(
      taskElement: dom.raw.Element,
      task: Task,
      expectedParentUl: Option[dom.raw.Element],
  ): Boolean = {
    if (taskElement == null) {
      false
    } else if (expectedParentUl.exists(ul => taskElement.parentNode != ul)) {
      false
    } else if (taskElement.textContent != expectedDomText(task)) {
      false
    } else if (task.contentString.isEmpty) {
      // Empty tasks always render a <br> (directly or inside .empty-collapsed-task-caret)
      taskElement.querySelector("br") != null
    } else {
      // Non-empty tasks render newlines via white-space: pre-wrap, never <br> elements
      taskElement.querySelector("br") == null
    }
  }

  @visibleForTesting private[document] def findCursorInDom(
      taskElement: dom.raw.Element,
      offsetInTask: Int,
  )(func: (dom.raw.Node, Int) => Unit): Unit = {
    def isTagNode(node: dom.raw.Node): Boolean =
      DomNodeUtils.asElement(node).exists(_.classList.contains("tag"))

    val nodes = walkDepthFirstPreOrder(taskElement).filterNot(n => isTagNode(n.node))

    val matchingNode = nodes.find { case NodeWithOffset(node, offsetSoFar, offsetAtEnd) =>
      node.nodeType == dom.raw.Node.TEXT_NODE &&
        offsetSoFar <= offsetInTask && offsetInTask <= offsetAtEnd
    } orElse nodes.find { case NodeWithOffset(node, offsetSoFar, offsetAtEnd) =>
      offsetSoFar <= offsetInTask && offsetInTask <= offsetAtEnd
    }

    matchingNode match {
      case Some(NodeWithOffset(node, offsetSoFar, _)) =>
        if (node == taskElement) {
          val tagCount = DomNodeUtils.children(taskElement).count(isTagNode)
          func(node, tagCount + offsetInTask - offsetSoFar)
        } else {
          func(node, offsetInTask - offsetSoFar)
        }
      case None =>
        val tagCount = DomNodeUtils.children(taskElement).count(isTagNode)
        func(taskElement, tagCount)
    }
  }

  @visibleForTesting private[document] def convertToMarkdown(tasks: Seq[Task]): String = {
    if (tasks.size == 1) {
      getOnlyElement(tasks).content.toMarkdown
    } else {
      val resultBuilder = StringBuilder.newBuilder
      val minimalIndentation = tasks.map(_.indentation).min
      for (task <- tasks) {
        val indentation = " " * ((task.indentation - minimalIndentation) * 2)
        resultBuilder.append(indentation)
        resultBuilder.append("- ")
        resultBuilder.append(task.content.toMarkdown.replace("\n", s"\n$indentation  "))
        resultBuilder.append("\n")
      }
      resultBuilder.toString
    }
  }

  @visibleForTesting private[document] def convertToClipboardData(
      document: Document,
      selection: IndexedSelection,
  ): ClipboardData = {
    case class Subtask(private val task: Task, private val startOffset: Int, private val endOffset: Int) {
      def content: TextWithMarkup = task.content.sub(startOffset, endOffset)
      def indentation: Int = task.indentation
      def collapsed: Boolean = task.collapsed
      def checked: Boolean = task.checked
      def tagsString: String = {
        if (isFullTask) {
          task.tags.mkString(",")
        } else {
          ""
        }
      }

      private def isFullTask: Boolean = {
        startOffset == 0 && endOffset == task.contentString.length
      }
    }

    val IndexedSelection(start, end) = selection
    val subtasks: Seq[Subtask] =
      document.tasks.zipWithIndex
        .filter { case (task, index) => start.seqIndex <= index && index <= end.seqIndex }
        .map { case (task, index) =>
          Subtask(
            task,
            startOffset = if (index == start.seqIndex) start.offsetInTask else 0,
            endOffset = if (index == end.seqIndex) end.offsetInTask else task.contentString.length,
          )
        }
    def tagsAttribute(subtask: Subtask): String = {
      if (subtask.tagsString.nonEmpty) {
        s""" piga-tags="${subtask.tagsString}""""
      } else {
        ""
      }
    }
    def collapsedAttribute(subtask: Subtask): String = {
      if (subtask.collapsed) {
        s""" piga-collapsed="true""""
      } else {
        ""
      }
    }
    def checkedAttribute(subtask: Subtask): String = {
      if (subtask.checked) {
        s""" piga-checked="true""""
      } else {
        ""
      }
    }

    ClipboardData(
      htmlText = {
        if (subtasks.size == 1) {
          val task = getOnlyElement(subtasks)
          val innerHtml = task.content.toHtml
          s"""<span piga="true"${checkedAttribute(task)}${tagsAttribute(task)}>$innerHtml</span>"""
        } else {
          val resultBuilder = StringBuilder.newBuilder
          val baseIndentation = subtasks.map(_.indentation).min - 1
          var lastIndentation = baseIndentation
          for (subtask <- subtasks) {
            for (i <- lastIndentation until subtask.indentation) {
              resultBuilder.append("<ul>")
            }
            for (i <- subtask.indentation until lastIndentation) {
              resultBuilder.append("</ul>")
            }
            resultBuilder.append(s"""<li piga="true"${collapsedAttribute(subtask)}${checkedAttribute(
              subtask
            )}${tagsAttribute(
              subtask
            )}>""")
            resultBuilder.append(subtask.content.toHtml)
            resultBuilder.append("</li>")
            lastIndentation = subtask.indentation
          }
          for (i <- baseIndentation until lastIndentation) {
            resultBuilder.append("</ul>")
          }
          resultBuilder.toString
        }
      },
      plainText = subtasks.map(_.content.contentString).mkString("\n"),
    )
  }

  @visibleForTesting private[document] def clipboardStringToReplacement(
      clipboardData: ClipboardData,
      baseFormatting: Formatting,
  ): Replacement = {
    case class PigaAttributes(tags: Seq[String], collapsed: Boolean, checked: Boolean)
    def getPigaAttributes(nodes: Seq[dom.raw.Node]): PigaAttributes = {
      nodes.find(node => getAttributeOrEmpty(node, "piga") == "true") match {
        case Some(node) =>
          PigaAttributes(
            tags = Splitter.on(',').omitEmptyStrings().split(getAttributeOrEmpty(node, "piga-tags")),
            collapsed = getAttributeOrEmpty(node, "piga-collapsed") == "true",
            checked = getAttributeOrEmpty(node, "piga-checked") == "true",
          )
        case None =>
          println("  Warning: Could not find a node with the piga attribute")
          PigaAttributes(tags = Seq(), collapsed = false, checked = false)
      }
    }
    def containsNodeWithPigaAttribute(node: dom.raw.Node): Boolean = {
      if (getAttributeOrEmpty(node, "piga") == "true") {
        true
      } else {
        children(node).exists(containsNodeWithPigaAttribute)
      }
    }
    def nodeWithGoogleDocsAttribute(node: dom.raw.Node): Option[dom.raw.Node] = {
      if (getAttributeOrEmpty(node, "id").startsWith("docs-internal-guid")) {
        Some(node)
      } else {
        children(node).flatMap(nodeWithGoogleDocsAttribute).headOption
      }
    }
    def containsListItem(node: dom.raw.Node): Boolean = {
      if (nodeIsLi(node)) {
        true
      } else {
        children(node).exists(containsListItem)
      }
    }

    val parts = {
      val partsBuilder = mutable.Buffer[Replacement.Part]()

      def addPastedText(rootNode: dom.raw.Node): Unit = {
        def addPastedPigaText(nodes: Seq[dom.raw.Node], nextRelativeIndentation: Int): Unit = {
          if (nodes.exists(containsListItem)) { // Multiple tasks in potentially nested <ul>
            for (node <- nodes) {
              if (containsListItem(node)) {
                if (nodeIsLi(node)) {
                  val attributes = getPigaAttributes(Seq(node))
                  partsBuilder.append(
                    Replacement.Part(
                      TextWithMarkup.fromHtmlNodes(Seq(node), baseFormatting, alreadySanitized = false),
                      zeroIfNegative(nextRelativeIndentation),
                      collapsed = attributes.collapsed,
                      checked = attributes.checked,
                      tags = attributes.tags,
                    )
                  )
                } else {
                  addPastedPigaText(
                    children(node),
                    nextRelativeIndentation =
                      if (nodeIsList(node)) nextRelativeIndentation + 1 else nextRelativeIndentation,
                  )
                }
              }
            }
          } else { // this is a single line
            val attributes = getPigaAttributes(nodes ++ nodes.flatMap(children))
            partsBuilder.append(
              Replacement.Part(
                TextWithMarkup.fromHtmlNodes(nodes, baseFormatting, alreadySanitized = false),
                zeroIfNegative(nextRelativeIndentation),
                collapsed = attributes.collapsed,
                checked = attributes.checked,
                tags = attributes.tags,
              )
            )
          }
        }

        def addPastedNonPigaText(
            nodes: Seq[dom.raw.Node],
            nextRelativeIndentation: Int,
            insideListItem: Boolean,
        ): Unit = {
          val childNodesWithoutLi = mutable.Buffer[dom.raw.Node]()

          def pushChildNodesWithoutLi(): Unit = {
            if (childNodesWithoutLi.nonEmpty) {
              val parsedText =
                TextWithMarkup.fromHtmlNodes(childNodesWithoutLi, baseFormatting, alreadySanitized = false)
              if (insideListItem) {
                partsBuilder.append(Replacement.Part(parsedText, zeroIfNegative(nextRelativeIndentation)))
              } else {
                for (line <- parsedText.splitByNewlines()) {
                  partsBuilder.append(Replacement.Part(line, zeroIfNegative(nextRelativeIndentation)))
                }
              }
              childNodesWithoutLi.clear()
            }
          }

          for (node <- nodes) {
            if (containsListItem(node)) {
              pushChildNodesWithoutLi()
              addPastedNonPigaText(
                children(node),
                nextRelativeIndentation =
                  if (nodeIsList(node)) nextRelativeIndentation + 1 else nextRelativeIndentation,
                insideListItem = true,
              )
            } else {
              childNodesWithoutLi.append(node)
            }
          }

          pushChildNodesWithoutLi()
        }

        def withoutLink(f: Formatting): Formatting = {
          f.copy(link = None)
        }

        if (containsNodeWithPigaAttribute(rootNode)) {
          addPastedPigaText(Seq(rootNode), nextRelativeIndentation = -1)
        } else if (nodeWithGoogleDocsAttribute(rootNode).isDefined) {
          // Workaround: Pastes from Google Docs sometimes contain a <b> node surrounding the paste, even if
          // the pasted text itself is not supposed to be bold. Taking only the children of that node fixed
          // the problem.
          val childrenOfDocsNode = children(nodeWithGoogleDocsAttribute(rootNode).get)
          addPastedNonPigaText(childrenOfDocsNode, nextRelativeIndentation = -1, insideListItem = false)
        } else {
          addPastedNonPigaText(Seq(rootNode), nextRelativeIndentation = -1, insideListItem = false)

          // Don't copy formatting if there is only a single task with uniform formatting (except link). This avoids
          // inserting e.g. code font because the snippet comes from an IDE.
          if (partsBuilder.size == 1) {
            val replacementPart = getOnlyElement(partsBuilder)
            val formattingAtStart = withoutLink(replacementPart.content.formattingAtCursor(0))
            if (replacementPart.content.hasFormattingEverywhere(f => withoutLink(f) == formattingAtStart)) {
              partsBuilder.update(
                0,
                replacementPart.copy(content =
                  replacementPart.content.withFormatting(f => baseFormatting.copy(link = f.link))
                ),
              )
            }
          }
        }
      }

      if (clipboardData.htmlText.nonEmpty) {
        val htmlElement = {
          val resultHolder = dom.document.createElement("span")
          resultHolder.innerHTML = clipboardData.htmlText
          resultHolder
        }
        addPastedText(htmlElement)
      } else {
        Splitter.on('\n').split(clipboardData.plainText).foreach { line =>
          partsBuilder.append(
            Replacement.Part(
              content = TextWithMarkup.fromUnsanitizedString(line, formatting = baseFormatting),
              indentationRelativeToCurrent = 0,
            )
          )
        }
      }

      partsBuilder.toVector
    }

    if (baseFormatting.code && clipboardData.plainText.nonEmpty) {
      // Paste as plain text if this is a code block
      Replacement.fromString(clipboardData.plainText, baseFormatting)
    } else if (parts.nonEmpty) {
      Replacement(parts)
    } else {
      Replacement.empty
    }
  }

  private def elementIsFullyInView(element: dom.raw.Element): Boolean = {
    val rect = element.getBoundingClientRect

    rect.top >= 0 &&
    rect.left >= 0 &&
    rect.bottom <= dom.window.innerHeight &&
    rect.right <= dom.window.innerWidth
  }

  private def maybeGetTaskElement(cursor: IndexedCursor): Option[dom.raw.Element] =
    Option(dom.document.getElementById(s"teli-${cursor.seqIndex}"))

  private def getTaskElement(cursor: IndexedCursor): dom.raw.Element = maybeGetTaskElement(cursor) match {
    case Some(e) => e
    case None    => throw new IllegalStateException(s"Could not find <li> task with seqIndex=${cursor.seqIndex}")
  }

  private def getAnyLinkInSelection(
      selection: IndexedSelection
  )(implicit document: Document): Option[String] = {
    val cursor = selection.end
    val taskElement = getTaskElement(selection.end)
    val nodeAtCursor: dom.raw.Node = walkDepthFirstPreOrder(taskElement)
      .find { case NodeWithOffset(node, offsetSoFar, offsetAtEnd) =>
        offsetSoFar <= cursor.offsetInTask && cursor.offsetInTask <= offsetAtEnd
      }
      .get
      .node

    def nodeAndParents(node: dom.raw.Node): Stream[dom.raw.Node] = node match {
      case `taskElement` => Stream.empty
      case _             => node #:: nodeAndParents(node.parentNode)
    }
    nodeAndParents(nodeAtCursor).collectFirst(node =>
      DomNodeUtils.parseNode(node) match {
        case ParsedNode.A(element) => element.getAttribute("href")
      }
    )
  }

  private def zeroIfNegative(i: Int): Int = if (i < 0) 0 else i

  @visibleForTesting private[document] case class Replacement(parts: Seq[Replacement.Part]) {
    def contentString: String = parts.map(_.contentString).mkString
  }
  @visibleForTesting private[document] object Replacement {
    def create(firstPartContent: TextWithMarkup, otherParts: Part*): Replacement =
      Replacement(Part(firstPartContent, indentationRelativeToCurrent = 0) :: List(otherParts: _*))
    def fromString(string: String, formatting: Formatting): Replacement =
      Replacement.create(TextWithMarkup.fromUnsanitizedString(string, formatting))
    def newEmptyTask(indentationRelativeToCurrent: Int = 0): Replacement =
      Replacement.create(
        TextWithMarkup.empty,
        Part(content = TextWithMarkup.empty, indentationRelativeToCurrent = indentationRelativeToCurrent),
      )
    def empty: Replacement = Replacement.create(TextWithMarkup.empty)

    case class Part(
        content: TextWithMarkup,
        indentationRelativeToCurrent: Int,
        collapsed: Boolean = false,
        checked: Boolean = false,
        tags: Seq[String] = Seq(),
    ) {
      def contentString: String = content.contentString
    }
  }

  private case class SingletonFormating(cursor: DetachedCursor, formatting: Formatting)

  @visibleForTesting private[document] case class ClipboardData(htmlText: String, plainText: String) {
    def trimWhitespace(): ClipboardData = ClipboardData(
      htmlText = htmlText.trim,
      plainText = plainText.trim,
    )
  }
  @visibleForTesting private[document] object ClipboardData {
    def fromEvent(event: ReactClipboardEventFromInput): ClipboardData = {
      fromData(event.clipboardData)
    }

    def fromEvent(event: ClipboardEvent) = {
      fromData(event.clipboardData)
    }

    private def fromData(clipboardData: DataTransfer) = {
      ClipboardData(
        htmlText = clipboardData.getData("text/html"),
        plainText = clipboardData.getData("text/plain"),
      )
    }

  }

  private final class DuplicateKeypressWorkaroundManager {
    private val lastEventFingerprints: mutable.Queue[EventFingerprint] = new mutable.Queue()

    def recordAndIsDuplicate(
        event: dom.Event,
        eventContentFingerprint: String,
    ): Boolean = {
      val fingerprint = EventFingerprint(
        eventTimestamp = event.timeStamp,
        eventType = event.`type`,
        eventContentFingerprint = eventContentFingerprint,
      )

      if (lastEventFingerprints contains fingerprint) {
        true
      } else {
        lastEventFingerprints.enqueue(fingerprint)
        if (lastEventFingerprints.size > 10) {
          lastEventFingerprints.dequeue()
        }
        false
      }
    }

    private case class EventFingerprint(
        eventTimestamp: Double,
        eventType: String,
        eventContentFingerprint: String,
    )
    private object EventFingerprint {
      val nullInstance: EventFingerprint = EventFingerprint(0, "", "")
    }
  }
}
