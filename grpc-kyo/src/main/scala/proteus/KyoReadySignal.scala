package proteus

import kyo.*
import kyo.AllowUnsafe.embrace.danger

final private[proteus] class KyoReadySignal(isReady: => Boolean) {
  private val readyEvents = Channel.Unsafe.init[Unit](1)

  val await: Unit < Async =
    Loop.whileTrue(Sync.defer(!isReady)) {
      Abort.run[Closed](readyEvents.safe.take).unit
    }

  def signal(): Unit = { val _ = readyEvents.offer(()) }
}
