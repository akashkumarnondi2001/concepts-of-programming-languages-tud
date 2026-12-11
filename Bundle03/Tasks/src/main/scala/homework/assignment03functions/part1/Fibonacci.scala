package homework.assignment03functions.part1

import interpreters.conditionals.ConditionalsSubstitution.*

object Fibonacci {

  import scala.language.implicitConversions

  // --------------------------------------------
  // --- MY CHANGES BELOW THIS LINE ---
  // --------------------------------------------

  val fibDefs: Map[String, FunDef] =
    Map(
      "fib" -> FunDef(
        "n",
        If0(
          "n",
          0,
          If0(
            Sub("n", 1),
            1,
            Add(
              App("fib", Sub("n", 1)),
              App("fib", Sub("n", 2))
            )
          )
        )
      )
    )

}
