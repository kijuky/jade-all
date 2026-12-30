package io.github.kijuky.jade.load

import com.sun.management.UnixOperatingSystemMXBean

import java.lang.management.ManagementFactory

/** GC の後にも残っているものの数です。増え続けていれば、片づけ忘れです。 */
private[load] object Usage {

  def of(platform: LoadPlatform): Map[String, String] = {
    // 1 回目の GC で、後片づけの待ち行列に入るものがあります
    System.gc()
    Thread.sleep(200)
    System.gc()
    val heap = ManagementFactory.getMemoryMXBean.getHeapMemoryUsage.getUsed
    val files =
      ManagementFactory.getOperatingSystemMXBean match {
        case system: UnixOperatingSystemMXBean =>
          system.getOpenFileDescriptorCount
        case _ => 0L
      }
    Map(
      "heapKB" -> (heap / 1024).toString,
      "threads" -> ManagementFactory.getThreadMXBean.getThreadCount.toString,
      "files" -> files.toString,
      "fibers" -> platform.fibers.toString,
      "agents" -> platform.agents.toString
    )
  }
}
