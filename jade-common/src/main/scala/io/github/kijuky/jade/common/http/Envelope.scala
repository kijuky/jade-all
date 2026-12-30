package io.github.kijuky.jade.common.http

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import org.w3c.dom.Element
import org.w3c.dom.NodeList

import java.io.ByteArrayInputStream
import java.nio.charset.Charset
import java.nio.charset.StandardCharsets
import java.time.Instant
import java.time.ZoneOffset
import java.time.format.DateTimeFormatter
import java.util.Base64
import javax.xml.parsers.DocumentBuilderFactory
import scala.util.Try

/** メッセージのエンベロープの XML 表現（FIPA SC00085）のうち、配送に使う項目です。 */
private[jade] final case class Envelope(
    to: Seq[AgentId],
    from: Option[AgentId],
    payloadEncoding: Charset,
    // ユーザー定義の項目のうち、バイト列にするものです。名前、型、中身の順です
    properties: Seq[(String, String, Array[Byte])]
) {
  def encode(representation: String, length: Int, date: Instant): String =
    XmlDocument("envelope")(xml => {
      xml.element("params", "index" -> "1") {
        xml.element("to")(to.foreach(Envelope.agent(xml, _)))
        from.foreach(id => xml.element("from")(Envelope.agent(xml, id)))
        xml.text("acl-representation", representation)
        xml.text("payload-length", length.toString)
        xml.text("payload-encoding", payloadEncoding.name)
        xml.text("date", Envelope.dateTime.format(date))
        xml.element("intended-receiver")(to.foreach(Envelope.agent(xml, _)))
        properties.foreach((name, kind, value) => {
          val encoded = Base64.getEncoder.encodeToString(value)
          xml.element("user-defined", "href" -> name, "type" -> kind)(
            xml.characters(encoded)
          )
        })
      }
    })
}

private[jade] object Envelope {
  private val dateTime =
    DateTimeFormatter
      .ofPattern("yyyyMMdd'Z'HHmmssSSS")
      .withZone(ZoneOffset.UTC)

  /** 宛先は intended-receiver を優先します。無ければ to です。 */
  def decode(xml: Array[Byte]): Either[String, Envelope] =
    Try {
      val factory = DocumentBuilderFactory.newInstance()
      // 外から受け取る XML なので、DTD は読みません
      factory.setFeature(
        "http://apache.org/xml/features/disallow-doctype-decl",
        true
      )
      val root =
        factory
          .newDocumentBuilder()
          .parse(ByteArrayInputStream(xml))
          .getDocumentElement
      // params は複数あると、後のものが前の項目を上書きします
      def last(tag: String): Option[Element] =
        elements(root.getElementsByTagName(tag)).lastOption
      def agents(tag: String): Seq[AgentId] =
        last(tag).fold(Nil)(children(_, "agent-identifier").map(agentId))
      val intended = agents("intended-receiver")
      Envelope(
        to = if (intended.nonEmpty) intended else agents("to"),
        from = agents("from").headOption,
        payloadEncoding =
          last("payload-encoding")
            .fold(StandardCharsets.US_ASCII)(e => {
              Charset.forName(e.getTextContent.trim)
            }),
        properties = userDefined(root)
      )
    }.toEither.left.map(_.getMessage)

  // 読めない Base64 の項目は、無いものとします
  private def userDefined(
      root: Element
  ): Seq[(String, String, Array[Byte])] =
    elements(root.getElementsByTagName("user-defined")).flatMap(element => {
      Try(
        Base64.getMimeDecoder.decode(element.getTextContent.trim)
      ).toOption.map(value => {
        (element.getAttribute("href"), element.getAttribute("type"), value)
      })
    })

  private def agentId(element: Element): AgentId = {
    val name =
      children(element, "name").headOption.fold("")(_.getTextContent.trim)
    val urls = children(element, "addresses").flatMap(children(_, "url"))
    AgentId(name, urls.map(url => TransportAddress(url.getTextContent.trim)))
  }

  private def elements(nodes: NodeList): Seq[Element] =
    (0 until nodes.getLength).map(nodes.item).collect { case e: Element => e }

  private def children(element: Element, tag: String): Seq[Element] =
    elements(element.getChildNodes).filter(_.getTagName == tag)

  private def agent(xml: XmlDocument, id: AgentId): Unit = {
    xml.element("agent-identifier") {
      xml.text("name", id.name)
      xml.element("addresses")(id.addresses.foreach(xml.text("url", _)))
    }
  }
}
