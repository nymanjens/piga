package hydro.models.access.webworker

import utest._

import scala.async.Async.async
import scala.async.Async.await
import scala.collection.immutable.Seq
import scala.collection.mutable
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

object LocalDatabaseWebWorkerApiImplTest extends TestSuite {

  override def tests = TestSuite {
    "areEquivalentEntities" - {
      "empty dictionaries" - {
        LocalDatabaseWebWorkerApiImpl.areEquivalentEntities(js.Dictionary(), js.Dictionary()) ==> true
      }

      "filters special keys" - {
        LocalDatabaseWebWorkerApiImpl.areEquivalentEntities(
          fromLoki = js.Dictionary(
            "meta" -> 5,
            "$loki" -> 6,
            "x" -> 7,
          ),
          fromClient = js.Dictionary(
            "x" -> 7
          ),
        ) ==> true
      }

      "with primitives" - {
        LocalDatabaseWebWorkerApiImpl.areEquivalentEntities(
          fromLoki = js.Dictionary(
            "string" -> "abc",
            "int" -> 6,
            "float" -> 7.3,
          ),
          fromClient = js.Dictionary(
            "string" -> "abc",
            "int" -> 6,
            "float" -> 7.3,
          ),
        ) ==> true
        LocalDatabaseWebWorkerApiImpl.areEquivalentEntities(
          fromLoki = js.Dictionary(
            "string" -> "abc",
            "int" -> 6,
            "float" -> 7.3,
          ),
          fromClient = js.Dictionary(
            "string" -> "abc",
            "int" -> 6,
            "float" -> 7.4,
          ),
        ) ==> false
      }

      "with nested dictionaries" - {
        LocalDatabaseWebWorkerApiImpl.areEquivalentEntities(
          fromLoki = js.Dictionary(
            "nested" -> js.Dictionary(
              "x" -> 7
            )
          ),
          fromClient = js.Dictionary(
            "nested" -> js.Dictionary(
              "x" -> 7
            )
          ),
        ) ==> true
        LocalDatabaseWebWorkerApiImpl.areEquivalentEntities(
          fromLoki = js.Dictionary(
            "nested" -> js.Dictionary(
              "x" -> 7
            )
          ),
          fromClient = js.Dictionary(
            "nested" -> js.Dictionary(
              "x" -> 8
            )
          ),
        ) ==> false
      }

      "with arrays" - {
        LocalDatabaseWebWorkerApiImpl.areEquivalentEntities(
          fromLoki = js.Dictionary(
            "array" -> js.Array(1, 2, "3")
          ),
          fromClient = js.Dictionary(
            "array" -> js.Array(1, 2, "3")
          ),
        ) ==> true
        LocalDatabaseWebWorkerApiImpl.areEquivalentEntities(
          fromLoki = js.Dictionary(
            "array" -> js.Array(1, 2, "3")
          ),
          fromClient = js.Dictionary(
            "array" -> js.Array(1, 2, 3)
          ),
        ) ==> false
      }
    }

    "SaveCoalescer" - {
      "coalesces concurrent saves into active + single follow-up save" - async {
        val savePromises = mutable.Buffer[Promise[Unit]]()
        val coalescer = new LocalDatabaseWebWorkerApiImpl.SaveCoalescer(() => {
          val p = Promise[Unit]()
          savePromises += p
          p.future
        })

        val f1 = coalescer.save()
        val f2 = coalescer.save()
        val f3 = coalescer.save()

        // Only 1 underlying save should have started while active
        savePromises.size ==> 1
        f1.isCompleted ==> false
        f2.isCompleted ==> false
        f3.isCompleted ==> false

        // Completing save #1 resolves f1 and kicks off exactly 1 follow-up save for f2 & f3
        savePromises(0).success((): Unit)
        await(f1)
        savePromises.size ==> 2
        f2.isCompleted ==> false
        f3.isCompleted ==> false

        // Completing save #2 resolves both f2 and f3 with no extra save started
        savePromises(1).success((): Unit)
        await(Future.sequence(Seq(f2, f3)))
        savePromises.size ==> 2
      }
    }
  }
}
