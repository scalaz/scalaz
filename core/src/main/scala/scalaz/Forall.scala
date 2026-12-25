package scalaz

/** A universally quantified value.
  *
  * Construct a value by implementing `apply` for every type:
  * {{{
  * val empty = new Forall[Option] {
  *   def apply[A]: Option[A] = None
  * }
  * }}}
  */
trait Forall[P[_]] { self =>
  def apply[A]: P[A]

  /** `Forall` is an endofunctor in an endofunctor category */
  def map[Q[_]](f: P ~> Q): Forall[Q] = new Forall[Q] {
    def apply[A]: Q[A] = f(self.apply)
  }
}

object Forall extends Foralls
