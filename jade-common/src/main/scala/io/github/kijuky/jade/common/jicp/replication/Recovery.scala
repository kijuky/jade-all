// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.NodeCommand
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.registry.ContainerRegistry
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.NodeId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.runtime.Engine

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.jdk.CollectionConverters.*

/** 参加しているコンテナーをファイルに残し、メインコンテナーを起動し直したときに呼び戻します。
  *
  * JADE の FaultRecoveryService と同じく、コンテナーに、元のメインコンテナーは使えないと通知します。 通知を受けたコンテナーは、参加し直します。
  */
private[jade] final class Recovery(
    platformName: PlatformName,
    registry: ContainerRegistry,
    transport: JicpLink,
    local: LocalAgents
)(using engine: Engine) {
  private given ExecutionContext = engine.executionContext

  private val store = AtomicReference(Option.empty[Path])

  /** 前回残したコンテナーを呼び戻してから、この後の一覧を `file` に残します。
    *
    * 引き継いだメインコンテナーのように、もう参加しているコンテナーがあれば、増減を待たずに残します。
    * 参加しているコンテナーは呼び戻しません。参加し直して、名前が変わってしまいます。
    */
  def persist(file: Path): Future[Unit] =
    synchronized({
      store.set(Some(file))
      containers.map(present => {
        val absent =
          read(file).filterNot(node => present.exists(_.id == node.id))
        if (present.nonEmpty) write(file, present ++ absent)
        absent
      })(using ExecutionContext.parasitic)
    }).flatMap(Future.traverse(_)(recall)).map(_ => ())

  /** コンテナーが増えるか減るたびに呼びます。 */
  // 同時に増減しても、最後の一覧が残るように、1 つずつ順に書きます
  def save(): Unit =
    synchronized({
      store.get().foreach(file => {
        containers.foreach(write(file, _))(using ExecutionContext.parasitic)
      })
    })

  private def containers: Future[Seq[NodeRef]] =
    registry.read(_.containers.values.toSeq)

  // 1 行目はプラットフォームの名前で、後はコンテナーの番号とアドレスです
  private def read(file: Path): Seq[NodeRef] =
    if (!Files.exists(file)) Nil
    else {
      Files.readAllLines(file).asScala.toSeq match {
        case `platformName` +: lines =>
          lines.map(_.split('\t').toSeq).collect {
            case Seq(name, id, host, port) =>
              val address = Endpoint(Host(host), Port(port.toInt))
              NodeRef(
                ContainerName(name),
                NodeId(id.toInt),
                platformName,
                Seq(address)
              )
          }
        case _ => Nil
      }
    }

  private def write(file: Path, nodes: Seq[NodeRef]): Unit = {
    val lines =
      nodes.flatMap(node => {
        node.addresses.headOption.map(address => {
          Seq(node.name, node.id, address.host, address.port).mkString("\t")
        })
      })
    // 書いている途中で止まっても、前の内容が残るようにします
    val written = file.resolveSibling(s"${file.getFileName}.new")
    Files.write(written, (platformName +: lines).asJava)
    Files.move(written, file, StandardCopyOption.REPLACE_EXISTING)
    ()
  }

  private def recall(node: NodeRef): Future[Unit] =
    tell(node, own)

  /** コンテナーに、`dead` のメインコンテナーは使えず、こちらが代わりだと通知します。
    *
    * `dead` がこのアドレスと同じなら、起動し直したという通知になります。
    */
  def tell(node: NodeRef, dead: TransportAddress): Future[Unit] = {
    val command =
      Command(
        NodeCommand.PlatformManagerDead.code,
        node.id,
        Seq(Value.Text(dead), Value.Text(own))
      )
    transport
      .callAll(node, command)
      .map(_ => ())
      .recover(error => {
        local.warn(s"cannot recall ${node.name}: $error")
      })
  }

  /** このメインコンテナーがコンテナーを受け付ける、`jicp://` で始まるアドレスです。 */
  private def own: TransportAddress =
    TransportAddress(
      s"jicp://${transport.address.host}:${transport.address.port}"
    )
}
