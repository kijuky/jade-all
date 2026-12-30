package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import zio.Scope
import zio.ZIO
import zio.ZIOAppArgs
import zio.ZIOAppDefault

import java.nio.file.Path

/** 復旧に備えた ZIO のメインコンテナーです。別の JVM で起動して、強制終了させるのに使います。
  *
  * 引数は、コンテナーを受け付けるポートと、コンテナーを残すファイルです。
  */
object ZioRecoveringMain extends ZIOAppDefault {

  override def run: ZIO[ZIOAppArgs & Scope, Any, Any] =
    getArgs.flatMap(arguments => {
      start(Port(arguments(0).toInt), Path.of(arguments(1))) *> ZIO.never
    })

  /** `port` でコンテナーを受け付け、`file` に残します。 */
  def start(port: Port, file: Path): ZIO[Scope, Throwable, ZioPlatform] =
    ZioPlatform
      .main(
        PlatformName("net"),
        Endpoint.loopback(port),
        Endpoint.loopback(Port.Any)
      )
      .tap(_.persist(file))

  /** 別の JVM で起動します。 */
  def boot(port: Port, file: Path): Process =
    JadeProcesses.main(
      getClass.getName.stripSuffix("$"),
      port.toString,
      file.toString
    )
}
