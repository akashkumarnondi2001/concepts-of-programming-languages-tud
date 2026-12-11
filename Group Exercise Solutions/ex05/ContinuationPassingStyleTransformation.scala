package exercises.ex05continuations

import scala.util.boundary

object ContinuationPassingStyleTransformation {

  def sum(n: Int): Int =
    if n == 1 then
        1
    else
        n + sum(n - 1)

  //// SOLUTION: insert
  def sumCPS(n: Int, k: (Int) => Nothing): Nothing =
    if n == 0 then
        k(0)
    else
        sumCPS(n - 1, res => k(n + res))
  //// SOLUTION: end

  def insert(elem: Int, list: List[Int]): List[Int] =
    list match {
      case x :: xs =>
        if elem < x then
            elem :: list
        else
            x :: insert(elem, xs)
      case Nil => List(elem)
    }

  //// SOLUTION: insert
  def insertCPS(elem: Int, list: List[Int], k: List[Int] => Nothing): Nothing =
    list match {
      case x :: xs =>
        if elem < x then
            k(elem :: list)
        else
            insertCPS(elem, xs, res => k(x :: res))
      case Nil => k(List(elem))
    }
  //// SOLUTION: end

  def insertionSort(list: List[Int]): List[Int] =
    list match {
      case x :: xs => insert(x, insertionSort(xs))
      case Nil     => Nil
    }

  //// SOLUTION: insert
  def insertionSortCPS(list: List[Int], k: List[Int] => Nothing): Nothing =
    list match {
      case x :: xs => insertionSortCPS(
          xs,
          res => insertCPS(x, res, k)
        )
      case Nil => k(Nil)
    }
  //// SOLUTION: end

  def merge(left: List[Int], right: List[Int]): List[Int] =
    (left, right) match {
      case (x :: xs, y :: ys) =>
        if x < y then
            x :: merge(xs, right)
        else
            y :: merge(left, ys)
      case (Nil, _) => right
      case (_, Nil) => left
    }

  //// SOLUTION: insert
  def merge(left: List[Int], right: List[Int], k: List[Int] => Nothing): Nothing =
    (left, right) match {
      case (x :: xs, y :: ys) =>
        if x < y then
            merge(
              xs,
              right,
              res => k(x :: res)
            )
        else
            merge(
              left,
              ys,
              res => k(y :: res)
            )
      case (Nil, _) => k(right)
      case (_, Nil) => k(left)
    }
  //// SOLUTION: end

  def mergeSort(list: List[Int]): List[Int] =
    if list.size < 2 then
        list
    else {
      val (left, right) = list.splitAt(list.size / 2)
      merge(mergeSort(left), mergeSort(right))
    }

  //// SOLUTION: insert
  def mergeSortCPS(list: List[Int], k: List[Int] => Nothing): Nothing =
    if list.size < 2 then
        k(list)
    else {
      val (left, right) = list.splitAt(list.size / 2)
      mergeSortCPS(
        left,
        resLeft =>
          mergeSortCPS(
            right,
            resRight => merge(resLeft, resRight, k)
          )
      )
    }
  //// SOLUTION: end

  def quicksort(list: List[Int]): List[Int] =
    if list.sizeIs <= 1 then list
    else
        val pivot             = list.head
        val (smaller, larger) = list.tail.partition(x => x <= pivot)
        quicksort(smaller) concat (pivot :: quicksort(larger))

  //// SOLUTION: insert
  def quicksortCPS(list: List[Int], k: List[Int] => Nothing): Nothing =
    if list.sizeIs <= 1 then k(list)
    else
        val pivot             = list.head
        val (smaller, larger) = list.tail.partition(x => x <= pivot)
        quicksortCPS(
          smaller,
          slist =>
            quicksortCPS(
              larger,
              llist =>
                k(slist concat (pivot :: llist))
            )
        )
  //// SOLUTION: end

  def main(args: Array[String]): Unit = {
    /*
    //// SOLUTION: insert
     */
    //// SOLUTION: end
    println(boundary {
      sumCPS(10, boundary.break(_))
    })

    val testList = List(5, 3, 9, 0, 6, 1, 4, 2, 8, 7)
    println(boundary {
      insertionSortCPS(testList, boundary.break(_))
    })

    println(boundary {
      mergeSortCPS(testList, boundary.break(_))
    })

    println(boundary {
      quicksortCPS(testList, boundary.break(_))
    })

    val example = App(Fun("x", Add(Id("x"), Id("x"))), Sub(Num(2), Num(1)))

    // should print 8
    println(boundary {
      countFAECPS(example, boundary.break(_))
    })
    //// SOLUTION: insert
    /*
    //// SOLUTION: end
     */
  }

  sealed trait FAE
  case class Num(n: Int)                       extends FAE
  case class Add(lhs: FAE, rhs: FAE)           extends FAE
  case class Sub(lhs: FAE, rhs: FAE)           extends FAE
  case class Id(name: String)                  extends FAE
  case class Fun(param: String, bodyExpr: FAE) extends FAE
  case class App(funExpr: FAE, argExpr: FAE)   extends FAE

  def countFAE(expr: FAE): Int =
    expr match {
      case Num(_)                => 1
      case Add(lhs, rhs)         => countFAE(lhs) + countFAE(rhs) + 1
      case Sub(lhs, rhs)         => countFAE(lhs) + countFAE(rhs) + 1
      case Id(_)                 => 1
      case Fun(_, bodyExpr)      => countFAE(bodyExpr) + 1
      case App(funExpr, argExpr) => countFAE(funExpr) + countFAE(argExpr) + 1
    }

  //// SOLUTION: insert
  def countFAECPS(expr: FAE, k: Int => Nothing): Nothing =
    expr match {
      case Num(_)        => k(1)
      case Add(lhs, rhs) => countFAECPS(
          lhs,
          resLeft =>
            countFAECPS(
              rhs,
              resRight => k(resLeft + resRight + 1)
            )
        )
      case Sub(lhs, rhs) => countFAECPS(
          lhs,
          resLeft =>
            countFAECPS(
              rhs,
              resRight => k(resLeft + resRight + 1)
            )
        )
      case Id(_)            => k(1)
      case Fun(_, bodyExpr) => countFAECPS(
          bodyExpr,
          res => k(res + 1)
        )
      case App(funExpr, argExpr) => countFAECPS(
          funExpr,
          resFun =>
            countFAECPS(
              argExpr,
              resArg => k(resFun + resArg + 1)
            )
        )
    }
  //// SOLUTION: end

}
