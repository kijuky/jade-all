package io.github.kijuky.jade.original

import org.w3c.dom.Element
import test.common.xml.TestDescriptor
import test.common.xml.XMLManager

import javax.xml.parsers.DocumentBuilderFactory
import scala.util.Using

/** 公式の枠組みの、テストの一覧のファイルです。 */
private[original] object TestsList {
  // XMLManager.getTests は、sbt のテストのクラスローダーにあるファイルを見つけられません
  def read(list: String): Seq[TestDescriptor] =
    Using.resource(getClass.getClassLoader.getResourceAsStream(list))(file => {
      val tests =
        DocumentBuilderFactory
          .newInstance()
          .newDocumentBuilder()
          .parse(file)
          .getElementsByTagName("Test")
      Seq
        .tabulate(tests.getLength)(tests.item)
        .collect({ case test: Element => XMLManager.getTestDescriptor(test) })
    })
}
