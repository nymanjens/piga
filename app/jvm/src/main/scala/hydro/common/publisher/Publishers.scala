package hydro.common.publisher

import akka.NotUsed
import akka.stream.Attributes
import akka.stream.Outlet
import akka.stream.SourceShape
import akka.stream.scaladsl.Source
import akka.stream.stage.AsyncCallback
import akka.stream.stage.GraphStage
import akka.stream.stage.GraphStageLogic
import akka.stream.stage.OutHandler
import net.jcip.annotations.GuardedBy
import org.reactivestreams.Publisher
import org.reactivestreams.Subscriber
import org.reactivestreams.Subscription
import play.api.Logger

import scala.collection.immutable.Seq
import scala.collection.mutable
import scala.util.control.NonFatal

/** Utility methods for working with Reactive Streams Publishers and Akka Streams. */
object Publishers {

  private val logger = Logger(getClass)

  /**
   * Subscribes synchronously to `publisher` before computing `initialElements()`, then returns a
   * backpressure-safe Akka Streams `Source` emitting `initialElements` followed by transformed live events.
   *
   * Live events are buffered up to `bufferSize`; on overflow (including if the returned `Source` is never
   * materialized), the upstream subscription is cancelled immediately and the stream fails cleanly.
   */
  def toBoundedSourceWithInitialSnapshot[In, Out](
      publisher: Publisher[In],
      initialElements: () => Seq[Out],
      transform: In => Option[Out],
      bufferSize: Int = 256,
  ): Source[Out, NotUsed] = {
    require(bufferSize > 0, s"bufferSize must be positive, got $bufferSize")

    val state = new BoundedPublisherState[In, Out](transform, bufferSize)
    publisher.subscribe(state.subscriber)

    val initial =
      try {
        initialElements()
      } catch {
        case t: Throwable =>
          state.cancel()
          throw t
      }

    Source.fromGraph(new BoundedPublisherSource(initial.toVector, state))
  }

  private sealed trait PollResult[+Out]
  private object PollResult {
    final case class Element[Out](value: Out) extends PollResult[Out]
    case object Empty extends PollResult[Nothing]
    case object Completed extends PollResult[Nothing]
    final case class Failed(ex: Throwable) extends PollResult[Nothing]
  }

  private final class BoundedPublisherState[In, Out](
      transform: In => Option[Out],
      bufferSize: Int,
  ) {
    private val lock = new Object
    private var subscription: Option[Subscription] = None
    private val queue: mutable.Queue[Out] = mutable.Queue()
    private var completed: Boolean = false
    private var failure: Option[Throwable] = None
    private var cancelled: Boolean = false
    private var onEventCallback: Option[AsyncCallback[Unit]] = None

    val subscriber: Subscriber[In] = new Subscriber[In] {
      override def onSubscribe(s: Subscription): Unit = {
        val shouldCancel = lock.synchronized {
          if (cancelled || subscription.isDefined) {
            true
          } else {
            subscription = Some(s)
            false
          }
        }
        if (shouldCancel) {
          s.cancel()
        } else {
          s.request(Long.MaxValue)
        }
      }

      override def onNext(value: In): Unit = {
        var toCancel: Option[Subscription] = None
        var callbackToInvoke: Option[AsyncCallback[Unit]] = None

        lock.synchronized {
          if (!cancelled && !completed && failure.isEmpty) {
            val maybeOut =
              try {
                transform(value)
              } catch {
                case NonFatal(e) =>
                  failure = Some(e)
                  cancelled = true
                  queue.clear()
                  toCancel = subscription
                  subscription = None
                  callbackToInvoke = onEventCallback
                  None
              }

            maybeOut.foreach { out =>
              if (queue.size >= bufferSize) {
                val overflow = new IllegalStateException(
                  s"Push stream buffer overflow (max $bufferSize buffered elements)"
                )
                logger.warn(overflow.getMessage)
                failure = Some(overflow)
                cancelled = true
                queue.clear()
                toCancel = subscription
                subscription = None
                callbackToInvoke = onEventCallback
              } else {
                queue.enqueue(out)
                callbackToInvoke = onEventCallback
              }
            }
          }
        }

        toCancel.foreach(_.cancel())
        callbackToInvoke.foreach(_.invoke(()))
      }

      override def onError(t: Throwable): Unit = {
        val callbackToInvoke = lock.synchronized {
          if (!cancelled && !completed && failure.isEmpty) {
            failure = Some(t)
            cancelled = true
            subscription = None
            onEventCallback
          } else {
            None
          }
        }
        callbackToInvoke.foreach(_.invoke(()))
      }

      override def onComplete(): Unit = {
        val callbackToInvoke = lock.synchronized {
          if (!cancelled && !completed && failure.isEmpty) {
            completed = true
            subscription = None
            onEventCallback
          } else {
            None
          }
        }
        callbackToInvoke.foreach(_.invoke(()))
      }
    }

    def attachCallback(callback: AsyncCallback[Unit]): Boolean = lock.synchronized {
      onEventCallback = Some(callback)
      failure.isDefined || completed || queue.nonEmpty
    }

    def failureOption(): Option[Throwable] = lock.synchronized {
      failure
    }

    def isCompletedAndEmpty(): Boolean = lock.synchronized {
      completed && queue.isEmpty
    }

    def poll(): PollResult[Out] = lock.synchronized {
      failure match {
        case Some(ex) => PollResult.Failed(ex)
        case None =>
          if (queue.nonEmpty) {
            PollResult.Element(queue.dequeue())
          } else if (completed) {
            PollResult.Completed
          } else {
            PollResult.Empty
          }
      }
    }

    def cancel(): Unit = {
      val toCancel = lock.synchronized {
        cancelled = true
        onEventCallback = None
        queue.clear()
        val sub = subscription
        subscription = None
        sub
      }
      toCancel.foreach(_.cancel())
    }
  }

  private final class BoundedPublisherSource[In, Out](
      initialElements: Vector[Out],
      state: BoundedPublisherState[In, Out],
  ) extends GraphStage[SourceShape[Out]] {

    private val out: Outlet[Out] = Outlet("BoundedPublisherSource.out")
    override val shape: SourceShape[Out] = SourceShape(out)

    override def createLogic(inheritedAttributes: Attributes): GraphStageLogic = new GraphStageLogic(shape) {
      private var initialIndex = 0

      override def preStart(): Unit = {
        val callback = getAsyncCallback[Unit](_ => drain())
        if (state.attachCallback(callback)) {
          drain()
        }
      }

      setHandler(
        out,
        new OutHandler {
          override def onPull(): Unit = drain()
        },
      )

      override def postStop(): Unit = {
        state.cancel()
      }

      private def drain(): Unit = {
        state.failureOption() match {
          case Some(ex) =>
            failStage(ex)
          case None =>
            if (isAvailable(out)) {
              if (initialIndex < initialElements.length) {
                val elem = initialElements(initialIndex)
                initialIndex += 1
                push(out, elem)
                if (initialIndex >= initialElements.length && state.isCompletedAndEmpty()) {
                  completeStage()
                }
              } else {
                state.poll() match {
                  case PollResult.Element(elem) =>
                    push(out, elem)
                    if (state.isCompletedAndEmpty()) {
                      completeStage()
                    }
                  case PollResult.Completed =>
                    completeStage()
                  case PollResult.Failed(ex) =>
                    failStage(ex)
                  case PollResult.Empty =>
                }
              }
            } else if (initialIndex >= initialElements.length && state.isCompletedAndEmpty()) {
              completeStage()
            }
        }
      }
    }
  }

  /**
   * Returns the same publisher as the given one, except that the given `filterFunction` is applied to all
   * messages: Only when `filterFunction` returns true, will a message be published.
   */
  def filter[T](delegate: Publisher[T], filterFunction: T => Boolean): Publisher[T] =
    new FilterPublisher(delegate, filterFunction)

  /**
   * Returns the same publisher as the given one, except that the given `mappingFunction` is applied to all
   * messages.
   */
  def map[From, To](delegate: Publisher[From], mappingFunction: From => To): Publisher[To] =
    new MappingPublisher(delegate, mappingFunction)

  def combine[T](publishers: Publisher[_ <: T]*): Publisher[T] =
    new CombiningPublisher[T](publishers.toVector)

  /**
   * Returns a new publisher that is the same as the given publisher, except that the messages posted by the
   * given publisher are stored and replayed when the first subscriber is added to the returned subscriber.
   */
  def delayMessagesUntilFirstSubscriber[T](delegate: Publisher[T]): Publisher[T] =
    new ReplayingPublisher(delegate)

  private final class FilterPublisher[T](delegate: Publisher[T], filterFunction: T => Boolean)
      extends Publisher[T] {
    override def subscribe(outerSubscriber: Subscriber[_ >: T]): Unit = {
      delegate.subscribe(new Subscriber[T] {
        override def onSubscribe(subscription: Subscription): Unit = outerSubscriber.onSubscribe(subscription)
        override def onNext(t: T): Unit = {
          if (filterFunction(t)) {
            outerSubscriber.onNext(t)
          }
        }
        override def onError(t: Throwable): Unit = outerSubscriber.onError(t)
        override def onComplete(): Unit = outerSubscriber.onComplete()
      })
    }
  }

  private final class MappingPublisher[From, To](delegate: Publisher[From], mappingFunction: From => To)
      extends Publisher[To] {
    override def subscribe(outerSubscriber: Subscriber[_ >: To]): Unit = {
      delegate.subscribe(new Subscriber[From] {
        override def onSubscribe(subscription: Subscription): Unit = outerSubscriber.onSubscribe(subscription)
        override def onNext(t: From): Unit = outerSubscriber.onNext(mappingFunction(t))
        override def onError(t: Throwable): Unit = outerSubscriber.onError(t)
        override def onComplete(): Unit = outerSubscriber.onComplete()
      })
    }
  }

  private final class CombiningPublisher[T](delegatePublishers: Seq[Publisher[_ <: T]]) extends Publisher[T] {
    override def subscribe(outerSubscriber: Subscriber[_ >: T]): Unit = {
      for (delegate <- delegatePublishers)
        delegate.subscribe(new Subscriber[T] {
          override def onSubscribe(subscription: Subscription): Unit =
            outerSubscriber.onSubscribe(subscription)
          override def onNext(t: T): Unit = outerSubscriber.onNext(t)
          override def onError(t: Throwable): Unit = outerSubscriber.onError(t)
          override def onComplete(): Unit = outerSubscriber.onComplete()
        })
    }
  }

  private final class ReplayingPublisher[T](delegate: Publisher[T]) extends Publisher[T] {
    private val accumulatingSubscriber = new AccumulatingSubscriber()
    delegate.subscribe(accumulatingSubscriber)

    override def subscribe(subscriber: Subscriber[_ >: T]): Unit = {
      delegate.subscribe(subscriber)

      for (message <- accumulatingSubscriber.accumulatedMessages) {
        subscriber.onNext(message)
      }
      accumulatingSubscriber.cancelSubscription()
    }

    private final class AccumulatingSubscriber extends Subscriber[T] {
      @volatile private var subscription: Option[Subscription] = None
      private val accumulatedMessagesLock = new Object
      @GuardedBy("accumulatedMessagesLock") private var _accumulatedMessages: Seq[T] = Seq()

      override def onSubscribe(subscription: Subscription): Unit = {
        this.subscription = Some(subscription)
      }
      override def onNext(message: T): Unit = accumulatedMessagesLock.synchronized {
        _accumulatedMessages = _accumulatedMessages :+ message
      }
      override def onError(t: Throwable): Unit = {}
      override def onComplete(): Unit = {}

      def accumulatedMessages: Seq[T] = accumulatedMessagesLock.synchronized {
        _accumulatedMessages
      }

      def cancelSubscription(): Unit = {
        require(subscription.isDefined, "Expected subscription to be set")
        subscription.get.cancel()
      }
    }
  }
}
