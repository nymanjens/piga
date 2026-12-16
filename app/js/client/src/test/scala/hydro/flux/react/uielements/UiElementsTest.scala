package hydro.flux.react.uielements

import app.common.testing.TestModule
import app.flux.stores.GlobalMessagesStore.Message
import hydro.flux.react.uielements.Bootstrap.Variant
import hydro.flux.react.uielements.input.TextInput
import japgolly.scalajs.react.ReactDOM
import japgolly.scalajs.react.vdom.html_<^._
import org.scalajs.dom
import utest._

import scala.concurrent.Promise
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

object UiElementsTest extends TestSuite {
  implicit private val fakeI18n = new TestModule().fakeI18n

  override def tests = TestSuite {
    "GlobalMessages.alertVariant maps each message type to the right Bootstrap variant" - {
      GlobalMessages.alertVariant(Message.Type.Working) ==> Variant.info
      GlobalMessages.alertVariant(Message.Type.Success) ==> Variant.success
      GlobalMessages.alertVariant(Message.Type.Failure) ==> Variant.danger
    }

    "input.TextInput updates state when defaultValue prop changes" - {
      val container = dom.document.createElement("div")
      dom.document.body.appendChild(container)
      try {
        val ref = TextInput.ref()
        TextInput(ref = ref, name = "search", defaultValue = "initial").renderIntoDOM(container)
        ref().valueOrDefault ==> "initial"

        TextInput(ref = ref, name = "search", defaultValue = "updated").renderIntoDOM(container)
        ref().valueOrDefault ==> "updated"
      } finally {
        ReactDOM.unmountComponentAtNode(container)
        dom.document.body.removeChild(container)
      }
    }

    "WaitForFuture re-attaches when futureInput changes and ignores stale completions" - {
      val container = dom.document.createElement("div")
      dom.document.body.appendChild(container)
      val waitForFuture = new WaitForFuture[String]
      val p1 = Promise[String]()
      val p2 = Promise[String]()

      waitForFuture(p1.future, waitingElement = <.span("waiting"))(v => <.span(v)).renderIntoDOM(container)
      container.textContent ==> "waiting"

      // Replace with a second pending future before the first completes
      waitForFuture(p2.future, waitingElement = <.span("waiting"))(v => <.span(v)).renderIntoDOM(container)
      container.textContent ==> "waiting"

      p1.success("stale")
      p2.success("fresh")

      p2.future.flatMap(_ => scala.concurrent.Future(())).map { _ =>
        try {
          container.textContent ==> "fresh"
        } finally {
          ReactDOM.unmountComponentAtNode(container)
          dom.document.body.removeChild(container)
        }
      }
    }

    "WaitForFuture does not fail when future completes after unmount" - {
      val container = dom.document.createElement("div")
      dom.document.body.appendChild(container)
      val waitForFuture = new WaitForFuture[String]
      val p = Promise[String]()

      waitForFuture(p.future, waitingElement = <.span("waiting"))(v => <.span(v)).renderIntoDOM(container)
      container.textContent ==> "waiting"

      ReactDOM.unmountComponentAtNode(container)
      dom.document.body.removeChild(container)

      p.success("arrived-after-unmount")
      p.future.flatMap(_ => scala.concurrent.Future(())).map { _ =>
        container.textContent ==> ""
      }
    }
  }
}
