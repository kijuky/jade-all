package io.github.kijuky.jade.scaladsl

import jade.util.leap.ArrayList as LeapArrayList
import jade.util.leap.Iterator as LeapIterator
import jade.util.leap.List as LeapList

// JADE のコレクションは java.util のものではないので、CollectionConverters が使えません
extension (iterator: LeapIterator) {
  def toSeq[A]: Seq[A] = {
    val cursor = Iterator.continually(iterator).takeWhile(_.hasNext)
    cursor.map(_.next().asInstanceOf[A]).toVector
  }
}

extension (list: LeapList) {
  def toSeq[A]: Seq[A] =
    list.iterator.toSeq[A]
}

extension [A](elements: Seq[A]) {
  def toLeapList: LeapList = {
    val list = LeapArrayList()
    elements.foreach(list.add)
    list
  }
}
