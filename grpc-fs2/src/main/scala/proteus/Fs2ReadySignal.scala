package proteus

import java.util.concurrent.atomic.AtomicReference

import cats.effect.kernel.{Async, Deferred}
import cats.effect.std.Dispatcher

final private[proteus] class Fs2ReadySignal[F[_]](isReady: => Boolean, dispatcher: Dispatcher[F])(using F: Async[F]) {
  private def mkDeferred(): Deferred[F, Unit] = Deferred.unsafe[F, Unit]

  private val ref = new AtomicReference[Deferred[F, Unit]](mkDeferred())

  val await: F[Unit] = F.defer {
    // Capture deferred BEFORE the isReady check so a concurrent signal() is never lost.
    val current = ref.get()
    if (isReady) F.unit
    else current.get
  }

  def signal(): Unit = {
    val old = ref.getAndSet(mkDeferred())
    dispatcher.unsafeRunAndForget(old.complete(()))
  }
}
