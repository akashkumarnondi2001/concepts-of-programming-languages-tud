package homework.assignment03functions.part2

object HigherOrderScala {

  // --------------------------------------------
  // --- MY CHANGES BELOW THIS LINE ---
  // --------------------------------------------

  // Function 1: Composes two functions f and g into a new function (x => f(g(x))).
  // Demonstrates returning a newly constructed function closure.
  def compose[A, B, C](f: B => C, g: A => B): A => C = {
    (x: A) => f(g(x))
  }

  // Function 2: Combines two lists element-by-element using a caller-supplied function f.
  // Demonstrates passing behavior as a parameter to avoid duplicating traversal logic.
  def zipWith[A, B, C](xs: List[A], ys: List[B])(f: (A, B) => C): List[C] = {
    (xs, ys) match {
      case (x :: xTail, y :: yTail) => f(x, y) :: zipWith(xTail, yTail)(f)
      case _                        => Nil
    }
  }

}
