package fpinscala.errorhandling


import scala.{Option => _, Some => _, Either => _, _} // hide std library `Option`, `Some` and `Either`, since we are writing our own in this chapter

sealed trait Option[+A] {
  def map[B](f: A => B): Option[B] = this match {
    case None => None
    case Some(t) => Some(f(t))
  }

  def getOrElse[B>:A](default: => B): B = this match {
    case None => default
    case Some(t) => t
  }

  def flatMap[B](f: A => Option[B]): Option[B] = this match {
    case None => None
    case Some(t) => f(t)
  }

  def orElse[B>:A](ob: => Option[B]): Option[B] = this match {
    case None => ob
    case Some(t) => Some(t)
  }

  def filter(f: A => Boolean): Option[A] = this match {
    case Some(t) if f(t) => Some(t)
    case _ => None
  }
}
case class Some[+A](get: A) extends Option[A]
case object None extends Option[Nothing]

object Option {
  def failingFn(i: Int): Int = {
    val y: Int = throw new Exception("fail!") // `val y: Int = ...` declares `y` as having type `Int`, and sets it equal to the right hand side of the `=`.
    try {
      val x = 42 + 5
      x + y
    }
    catch { case e: Exception => 43 } // A `catch` block is just a pattern matching block like the ones we've seen. `case e: Exception` is a pattern that matches any `Exception`, and it binds this value to the identifier `e`. The match returns the value 43.
  }

  def failingFn2(i: Int): Int = {
    try {
      val x = 42 + 5
      x + ((throw new Exception("fail!")): Int) // A thrown Exception can be given any type; here we're annotating it with the type `Int`
    }
    catch { case e: Exception => 43 }
  }

  def mean(xs: Seq[Double]): Option[Double] =
    if (xs.isEmpty) None
    else Some(xs.sum / xs.length)
  def variance(xs: Seq[Double]): Option[Double] = ???

  def map2[A,B,C](a: Option[A], b: Option[B])(f: (A, B) => C): Option[C] = (a, b) match {
    case (_, None) => None
    case (None, _) => None
    case (Some(l), Some(r)) => Some(f(l,r))
  }

  def sequence[A](a: List[Option[A]]): Option[List[A]] = traverse(a)(_ => _)

  def traverse[A, B](a: List[A])(f: A => Option[B]): Option[List[B]] = foldRight(a, Some(Nil))(
    (element, z) => map2(z, f(element))((element, list) => Cons(element, list))
}
