package io.github.kijuky.jade.scaladsl

import jade.core.Agent
import jade.core.Profile
import jade.core.ProfileImpl
import jade.core.Runtime as JadeRuntime
import jade.wrapper.AgentContainer
import jade.wrapper.AgentController

import java.nio.file.Path
import scala.reflect.ClassTag

/** この JVM の中で動かすプラットフォームです。`close` で止めます。 */
final class Platform private (container: AgentContainer) extends AutoCloseable {

  /** 定義からエージェントを起動します。`arguments` は `argument` などで読めます。 */
  def start(
      name: String,
      definition: ScalaAgent,
      arguments: AnyRef*
  ): AgentController = {
    val instance = JadeAgent(definition)
    instance.setArguments(arguments.toArray)
    started(container.acceptNewAgent(name, instance))
  }

  /** クラス名でエージェントを起動します。Java で書いた JADE のエージェントにも使えます。 */
  def startClass[A <: Agent: ClassTag](
      name: String,
      arguments: AnyRef*
  ): AgentController = {
    val className = summon[ClassTag[A]].runtimeClass.getName
    started(container.createNewAgent(name, className, arguments.toArray))
  }

  private def started(agent: AgentController): AgentController = {
    agent.start()
    agent
  }

  override def close(): Unit = {
    container.getPlatformController.kill()
  }
}

object Platform {

  /** 127.0.0.1 で待ち受けるメインコンテナーを起動します。 */
  def start(port: Int, directory: Path): Platform =
    start(port, directory, "127.0.0.1")

  /** メインコンテナーを起動します。ほかのプラットフォームと通信する MTP は使いません。
    *
    * @param port コンテナーが使うポート
    * @param directory JADE が書き出すファイルの置き場所
    */
  def start(
      port: Int,
      directory: Path,
      host: String
  ): Platform = {
    val profile = ProfileImpl()
    profile.setParameter(Profile.MAIN_HOST, host)
    profile.setParameter(Profile.MAIN_PORT, port.toString)
    profile.setParameter(Profile.LOCAL_HOST, host)
    profile.setParameter(Profile.LOCAL_PORT, port.toString)
    profile.setParameter(Profile.FILE_DIR, s"$directory/")
    profile.setParameter("nomtp", "true")
    val runtime = JadeRuntime.instance()
    // プラットフォームを止めても JVM は終了させません
    runtime.setCloseVM(false)
    Platform(runtime.createMainContainer(profile))
  }
}
