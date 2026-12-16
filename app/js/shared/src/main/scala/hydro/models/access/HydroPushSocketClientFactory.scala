package hydro.models.access

import java.nio.ByteBuffer
import java.time.Instant

import app.AppVersion
import app.api.Picklers._
import app.api.ScalaJsApi.HydroPushSocketPacket
import app.api.ScalaJsApi.HydroPushSocketPacket.EntityModificationsWithToken
import app.api.ScalaJsApi.UpdateToken
import boopickle.Default.Unpickle
import hydro.common.JsLoggingUtils.logExceptions
import hydro.common.JsLoggingUtils.logFailure
import hydro.common.Listenable
import hydro.common.Listenable.WritableListenable
import hydro.common.SerializingTaskQueue
import hydro.common.time.Clock
import hydro.common.time.JavaTimeImplicits._
import hydro.common.websocket.WebsocketClient
import org.scalajs.dom
import org.scalajs.dom.raw.Event

import scala.async.Async.async
import scala.async.Async.await
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration._
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

final class HydroPushSocketClientFactory(implicit clock: Clock) {

  private val _pushClientsAreOnline: WritableListenable[Boolean] = WritableListenable(true)

  private[access] def createClient(
      name: String,
      updateToken: UpdateToken,
      onMessageReceived: EntityModificationsWithToken => Future[Unit],
  ): HydroPushSocketClient = {
    new HydroPushSocketClient(name, updateToken, onMessageReceived)
  }

  /** Returns true if a push client socket is open or if there is no reason to believe it wouldn't be able to open. */
  def pushClientsAreOnline: Listenable[Boolean] = _pushClientsAreOnline

  private[access] final class HydroPushSocketClient private[HydroPushSocketClientFactory] (
      name: String,
      updateToken: UpdateToken,
      onMessageReceived: EntityModificationsWithToken => Future[Unit],
  ) {

    private val firstMessageWasProcessedPromise: Promise[Unit] = Promise()
    private val incomingMessageQueue: SerializingTaskQueue = SerializingTaskQueue.create()

    private var lastUpdateToken: UpdateToken = updateToken
    private var lastStartToOpenTime: Instant = clock.nowInstant
    private var lastPacketTime: Instant = clock.nowInstant

    private var isClosed: Boolean = false
    private var reconnectTimerHandle: Option[js.timers.SetTimeoutHandle] = None
    private var watchdogTimerHandle: Option[js.timers.SetTimeoutHandle] = None
    private var activeHandle: Option[WebsocketClient.Handle[ByteBuffer]] = Some(
      openWebsocketClient(updateToken)
    )

    private val wakeupListener: js.Function1[Event, Unit] = _ =>
      logExceptions {
        onWakeupOrFocus()
      }
    private val visibilityChangeListener: js.Function1[Event, Unit] = _ =>
      logExceptions {
        val isHidden =
          dom.document.asInstanceOf[js.Dynamic].hidden.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false)
        if (!isHidden) {
          onWakeupOrFocus()
        }
      }

    dom.window.addEventListener("online", wakeupListener)
    dom.window.addEventListener("focus", wakeupListener)
    dom.window.addEventListener("pageshow", wakeupListener)
    dom.document.addEventListener("visibilitychange", visibilityChangeListener)
    startCheckingLastPacketTimeNotTooLongAgo()

    def firstMessageWasProcessedFuture: Future[Unit] = firstMessageWasProcessedPromise.future

    def close(): Unit = {
      isClosed = true
      cancelReconnectTimer()
      watchdogTimerHandle.foreach(js.timers.clearTimeout)
      watchdogTimerHandle = None

      val oldHandle = activeHandle
      activeHandle = None
      oldHandle.foreach(_.close())

      dom.window.removeEventListener("online", wakeupListener)
      dom.window.removeEventListener("focus", wakeupListener)
      dom.window.removeEventListener("pageshow", wakeupListener)
      dom.document.removeEventListener("visibilitychange", visibilityChangeListener)
    }

    private def onWakeupOrFocus(): Unit = {
      if (isClosed) {
        return
      }

      activeHandle match {
        case None =>
          openWebsocketIfEmpty()

        case Some(handle) =>
          val staleThreshold = java.time.Duration.ofSeconds(7)
          val now = clock.nowInstant
          if (handle.openFuture.value.exists(_.isFailure)) {
            forceReconnect("wakeup with failed WebSocket")
          } else if (!handle.openFuture.isCompleted && (now - lastStartToOpenTime) > staleThreshold) {
            forceReconnect("wakeup with stuck CONNECTING WebSocket")
          } else if (
            handle.openFuture.isCompleted &&
            (now - lastPacketTime) > staleThreshold &&
            (now - lastStartToOpenTime) > staleThreshold
          ) {
            forceReconnect("wakeup with stale WebSocket")
          }
      }
    }

    private def forceReconnect(reason: String): Unit = {
      if (isClosed) {
        return
      }
      println(s"  [$name] Reconnecting WebSocket ($reason)")
      cancelReconnectTimer()
      val oldHandle = activeHandle
      activeHandle = None
      oldHandle.foreach(_.close())
      openWebsocketIfEmpty()
    }

    private def openWebsocketIfEmpty(): Unit = {
      if (!isClosed && activeHandle.isEmpty) {
        cancelReconnectTimer()
        activeHandle = Some(openWebsocketClient(lastUpdateToken))
      }
    }

    private def scheduleReconnect(): Unit = {
      if (!isClosed && activeHandle.isEmpty && reconnectTimerHandle.isEmpty) {
        reconnectTimerHandle = Some(
          js.timers.setTimeout(10.seconds) {
            logExceptions {
              reconnectTimerHandle = None
              openWebsocketIfEmpty()
            }
          }
        )
      }
    }

    private def cancelReconnectTimer(): Unit = {
      reconnectTimerHandle.foreach(js.timers.clearTimeout)
      reconnectTimerHandle = None
    }

    private def openWebsocketClient(token: UpdateToken): WebsocketClient.Handle[ByteBuffer] = {
      lastStartToOpenTime = clock.nowInstant
      var thisHandle: WebsocketClient.Handle[ByteBuffer] = null

      def handleDisconnect(reason: String): Unit = {
        if (!isClosed && activeHandle.contains(thisHandle)) {
          activeHandle = None
          thisHandle.close()
          _pushClientsAreOnline.set(false)
          firstMessageWasProcessedPromise.tryFailure(
            new RuntimeException(s"[$name] $reason before first message was processed")
          )
          scheduleReconnect()
        }
      }

      thisHandle = WebsocketClient.openHandle[ByteBuffer](
        name = name,
        websocketPath = s"websocket/hydropush/$token/",
        onMessageReceived = bytes => {
          if (!isClosed && activeHandle.contains(thisHandle)) {
            // Update liveness immediately upon receiving any frame (before async processing)
            lastPacketTime = clock.nowInstant
            _pushClientsAreOnline.set(true)

            val packet = Unpickle[HydroPushSocketPacket].fromBytes(bytes)
            packet match {
              case modificationsWithToken: EntityModificationsWithToken =>
                logFailure {
                  incomingMessageQueue.schedule {
                    async {
                      await(onMessageReceived(modificationsWithToken))
                      lastUpdateToken = modificationsWithToken.nextUpdateToken
                      firstMessageWasProcessedPromise.trySuccess((): Unit)
                    }
                  }
                }
              case HydroPushSocketPacket.Heartbeat => // Do nothing
              case HydroPushSocketPacket.VersionCheck(versionString) =>
                if (versionString != AppVersion.versionString) {
                  println("  Detected that client version is outdated. Will reload page...")
                  dom.window.location.reload( /* forcedReload = */ true)
                }
            }
          }
        },
        onError = () => handleDisconnect("WebSocket encountered an error"),
        onClose = () => handleDisconnect("WebSocket was closed"),
      )

      thisHandle
    }

    /**
     * Checks that the last received packet (which includes heartbeats) was not too long ago. If it was too long ago,
     * the websocket is probably in a broken state, so it will be closed and recreated.
     */
    private def startCheckingLastPacketTimeNotTooLongAgo(): Unit = {
      val checkInterval = 5.seconds
      val heartbeatTimeout = java.time.Duration.ofSeconds(15)
      def cyclicLogic(): Unit = {
        try {
          logExceptions {
            activeHandle match {
              case Some(handle) if !isClosed =>
                val now = clock.nowInstant
                if (handle.openFuture.value.exists(_.isFailure)) {
                  forceReconnect("WebSocket open future failed")
                } else if (
                  !handle.openFuture.isCompleted &&
                  (now - lastStartToOpenTime) > heartbeatTimeout
                ) {
                  forceReconnect(s"WebSocket stuck in CONNECTING for >$heartbeatTimeout")
                } else if (
                  handle.openFuture.isCompleted &&
                  (now - lastPacketTime) > heartbeatTimeout &&
                  (now - lastStartToOpenTime) > heartbeatTimeout
                ) {
                  forceReconnect(s"WebSocket didn't receive heartbeat for >$heartbeatTimeout")
                }
              case _ =>
            }
          }
        } finally {
          if (!isClosed) {
            watchdogTimerHandle = Some(js.timers.setTimeout(checkInterval)(cyclicLogic()))
          }
        }
      }
      watchdogTimerHandle = Some(js.timers.setTimeout(checkInterval)(cyclicLogic()))
    }
  }
}
