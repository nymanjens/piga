package hydro.controllers

import hydro.common.publisher.Publishers
import hydro.common.publisher.TriggerablePublisher
import org.junit.runner._
import org.reactivestreams.Subscriber
import org.reactivestreams.Subscription
import org.specs2.mutable._
import org.specs2.runner._

import scala.collection.immutable.Seq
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

  "Publishers.toBoundedSourceWithInitialSnapshot" should {
    "cancel upstream subscription on buffer overflow even if never materialized" in {
      val publisher = new TriggerablePublisher[Int]()

      val _ = Publishers.toBoundedSourceWithInitialSnapshot[Int, Int](
        publisher = publisher,
        initialElements = () => Seq(0),
        transform = Some(_),
        bufferSize = 3,
      )

      publisher.subscriberCount mustEqual 1

      publisher.trigger(1)
      publisher.trigger(2)
      publisher.trigger(3)
      publisher.subscriberCount mustEqual 1

      // 4th buffered element overflows bufferSize=3 and immediately cancels upstream
      publisher.trigger(4)
      publisher.subscriberCount mustEqual 0
    }
  }
}
