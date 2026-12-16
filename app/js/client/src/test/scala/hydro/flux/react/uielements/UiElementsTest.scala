package hydro.flux.react.uielements

import app.flux.stores.GlobalMessagesStore.Message
import hydro.flux.react.uielements.Bootstrap.Variant
import hydro.flux.react.uielements.input.TextInput
import japgolly.scalajs.react.ReactDOM
import org.scalajs.dom
import utest._

object UiElementsTest extends TestSuite {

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
  }
}
