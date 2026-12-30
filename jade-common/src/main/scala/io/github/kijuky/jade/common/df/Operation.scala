package io.github.kijuky.jade.common.df

/** DF への依頼の種類です。`wireName` は内容に書く名前です。 */
enum Operation(val wireName: String) {
  case Register extends Operation("register")
  case Deregister extends Operation("deregister")
  case Modify extends Operation("modify")
  case Search extends Operation("search")
}

object Operation {
  def of(wireName: String): Option[Operation] =
    values.find(_.wireName == wireName)
}
