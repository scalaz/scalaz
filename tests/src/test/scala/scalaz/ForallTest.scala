package scalaz

object ForallTest extends SpecLite {
  "a polymorphic value can be mapped before choosing the type" in {
    val empty = new Forall[Option] {
      def apply[A]: Option[A] = None
    }
    val toList = new (Option ~> List) {
      def apply[A](fa: Option[A]): List[A] = fa.toList
    }
    val mapped = empty.map(toList)
    mapped.apply[Int].isEmpty && mapped.apply[String].isEmpty
  }
}
