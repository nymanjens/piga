package hydro.controllers

import hydro.common.publisher.TriggerablePublisher
import org.junit.runner._
import org.reactivestreams.Subscriber
import org.reactivestreams.Subscription
import org.specs2.mutable._
import org.specs2.runner._

import scala.collection.mutable

@RunWith(classOf[JUnitRunner])
class InternalApiPushSocketTest extends Specification {

  "TriggerablePublisher" should {
    "continue delivering to remaining subscribers when one subscriber throws" in {
      val publisher = new TriggerablePublisher[String]()
      val received = mutable.Buffer[String]()

      publisher.subscribe(new Subscriber[String] {
        override def onSubscribe(s: Subscription): Unit = {}
        override def onNext(t: String): Unit = throw new RuntimeException("boom")
        override def onError(t: Throwable): Unit = {}
        override def onComplete(): Unit = throw new RuntimeException("boom complete")
      })

      publisher.subscribe(new Subscriber[String] {
        override def onSubscribe(s: Subscription): Unit = {}
        override def onNext(t: String): Unit = received += t
        override def onError(t: Throwable): Unit = {}
        override def onComplete(): Unit = received += "COMPLETED"
      })

      publisher.trigger("hello")
      publisher.complete()

      received.toVector mustEqual Vector("hello", "COMPLETED")
    }
  }
}
