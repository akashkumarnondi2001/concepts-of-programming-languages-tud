package exercises.ex01basics

object Exercise01 {
  /* Main method */
  def main(args: Array[String]): Unit =
    println("Hello World!")
    // ...
}

/*
  Task 1: Factorial function in Scala

  Write one factorial function in each of the following styles.
	a) recursion, no mutation
	b) while loop with accumulator variable
	c) folding, no mutation
 */

object Factorial {

  def factorialA(n: Int): Int = //// SOLUTION: start
    if n <= 1 then 1 else n * factorialA(n - 1)
  //// SOLUTION: end

  def factorialB(n: Int): Int = //// SOLUTION: start
    {
      var acc     = 1
      var counter = n
      while counter > 1
      do
          acc = counter * acc
          counter -= 1
      acc
    }
  //// SOLUTION: end

  def factorialC(n: Int): Int = //// SOLUTION: start
    Range.inclusive(1, n).foldLeft(1)(_ * _)
  //// SOLUTION: end

}

/*
 * Task 2: Higher-Order Functions
 *
 * a) Arithmetics
 */
object Arithmetics {

  /*
   * 1) Write a recursive function 'sum' that sums up the elements of a list of numbers.
   */
  def sum(l: List[Int]): Int = //// SOLUTION: start
    l match {
      case Nil     => 0
      case x :: xs => x + sum(xs)
    }
  //// SOLUTION: end

  /*
   * 2) Write a recursive function 'prod' that builds the product of the elements in list of numbers.
   */
  def prod(l: List[Int]): Int = //// SOLUTION: start
    l match {
      case Nil     => 1
      case x :: xs => x * prod(xs)
    }
  //// SOLUTION: end

  /*
   * 3) Can you recognize similarities between 'sum' and 'prod'? Write a higher-order function 'fold' that
   *    abstracts over these similarities. Reimplement 'sum' and 'prod' in terms of 'fold'.
   */

  /*// SOLUTION: placeholder
  // def fold(...): ... =
  //   ...
   */
  //// SOLUTION: start
  def fold[A, R](l: List[A])(init: R, op: (A, R) => R): R = l match {
    case Nil     => init
    case x :: xs => op(x, fold(xs)(init, op))
  }
  //// SOLUTION: end

  def sumFold(l: List[Int]): Int = //// SOLUTION: start
    fold[Int, Int](l)(0, _ + _)
  //// SOLUTION: end

  def prodFold(l: List[Int]): Int = //// SOLUTION: start
    fold[Int, Int](l)(1, _ * _)
  //// SOLUTION: end
}

/*
 * b) Trees
 */
object Trees {

  trait Tree[A]
  case class Leaf[A](a: A)                   extends Tree[A]
  case class Node[A](l: Tree[A], r: Tree[A]) extends Tree[A]

  /*
   * 1) Write a recursive function 'sum' that sums up the elements of a tree of numbers.
   */

  def sumTree(tree: Tree[Int]): Int = //// SOLUTION: start
    tree match {
      case Leaf(a)    => a // identity(a)
      case Node(l, r) => sumTree(l) + sumTree(r)
    }
  //// SOLUTION: end

  /*
   * 2) Write a recursive function 'collectTree' that collects all elements stored in the leaves of a tree.
   */

  def collectTree[A](tree: Tree[A]): Set[A] = //// SOLUTION: start
    tree match {
      case Leaf(a)    => Set(a)
      case Node(l, r) => collectTree(l) ++ collectTree(r)
    }
  //// SOLUTION: end

  /*
   * 3) Can you recognize similarities between 'sumTree' and 'collectTree'? Write a higher-order function 'foldTree' that
   *    abstracts over these similarities. Reimplement 'sumTree' and 'collectTree' in terms of 'foldTree'.
   */

  /*// SOLUTION: placeholder
  // def foldTree(...): ... =
  //   ...
   */
  //// SOLUTION: start
  def foldTree[A, R](tree: Tree[A])(leaf: A => R, node: (R, R) => R): R = {

    def rec(t: Tree[A]): R = t match {
      case Leaf(a)    => leaf(a)
      case Node(l, r) => node(rec(l), rec(r))
    }

    rec(tree)
  }
  //// SOLUTION: end

  def sumTreeFold(tree: Tree[Int]): Int = //// SOLUTION: start
    foldTree[Int, Int](tree)(identity, _ + _)
  //// SOLUTION: end

  def collectTreeFold[A](tree: Tree[A]): Set[A] = //// SOLUTION: start
    foldTree[A, Set[A]](tree)(Set(_), _ ++ _)
  //// SOLUTION: end
}

/*
  Task 3: Scala code style

  Take a look at Scala coding styleguide:
  https://docs.scala-lang.org/style/

  Refactor your code above accordingly.

  Or live the simple life, your choice:
  https://scalameta.org/scalafmt/

 */
