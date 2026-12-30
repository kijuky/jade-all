package jade.imtp.leap

/** 同じ JVM の JADE が、通信を閉じ終えたかを調べます。JADE の外から見えないので、JADE のパッケージに置きます。 */
object LocalDispatcher {
  def closed: Boolean = {
    // 名前は、これから起動するプラットフォームが決めるので、ここでは決めません
    val unnamed = Option.empty[String].orNull
    CommandDispatcher.getDispatcher(unnamed).getLocalURLs.isEmpty
  }
}
