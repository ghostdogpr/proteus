package proteus

import java.util.concurrent.atomic.AtomicReference

import zio.*

final private[proteus] class ZioReadySignal(isReady: => Boolean, runtime: Runtime[Any]) {
  private def mkPromise(): Promise[Nothing, Unit] =
    Unsafe.unsafely(Promise.unsafe.make[Nothing, Unit](FiberId.None))

  private val ref = new AtomicReference[Promise[Nothing, Unit]](mkPromise())

  val await: UIO[Unit] = ZIO.suspendSucceed {
    // Capture promise BEFORE the isReady check so a concurrent signal() is never lost.
    val current = ref.get()
    if (isReady) ZIO.unit
    else current.await
  }

  def signal(): Unit = {
    val old = ref.getAndSet(mkPromise())
    Unsafe.unsafely(runtime.unsafe.run(old.succeed(())).getOrThrowFiberFailure(): Unit)
  }
}
