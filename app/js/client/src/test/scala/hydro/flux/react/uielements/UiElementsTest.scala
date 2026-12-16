package hydro.flux.react.uielements

import app.flux.stores.GlobalMessagesStore.Message
import hydro.flux.react.uielements.Bootstrap.Variant
import utest._

object UiElementsTest extends TestSuite {

  override def tests = TestSuite {
    "GlobalMessages.alertVariant maps each message type to the right Bootstrap variant" - {
      GlobalMessages.alertVariant(Message.Type.Working) ==> Variant.info
      GlobalMessages.alertVariant(Message.Type.Success) ==> Variant.success
      GlobalMessages.alertVariant(Message.Type.Failure) ==> Variant.danger
    }
  }
}
