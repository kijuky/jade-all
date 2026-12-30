package io.github.kijuky.jade.common.http

import java.io.StringWriter
import javax.xml.stream.XMLOutputFactory
import javax.xml.stream.XMLStreamWriter

/** JDK の [[XMLStreamWriter]] で XML を書きます。値のエスケープは、JDK に任せます。 */
private[jade] final class XmlDocument private (writer: XMLStreamWriter) {

  def element(name: String, attributes: (String, String)*)(
      content: => Unit
  ): Unit = {
    writer.writeStartElement(name)
    attributes.foreach({ case (key, value) =>
      writer.writeAttribute(key, value)
    })
    content
    writer.writeEndElement()
  }

  def text(name: String, value: String): Unit = {
    element(name)(characters(value))
  }

  def characters(value: String): Unit = {
    writer.writeCharacters(value)
  }
}

private[jade] object XmlDocument {

  /** `root` を最も外側の要素にした文書を返します。 */
  def apply(root: String)(content: XmlDocument => Unit): String = {
    val out = StringWriter()
    val writer = XMLOutputFactory.newFactory().createXMLStreamWriter(out)
    val document = new XmlDocument(writer)
    writer.writeStartDocument("1.0")
    document.element(root)(content(document))
    writer.writeEndDocument()
    writer.close()
    out.toString
  }
}
