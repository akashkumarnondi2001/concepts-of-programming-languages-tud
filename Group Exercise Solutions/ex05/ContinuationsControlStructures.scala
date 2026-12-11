package exercises.ex05continuations

import interpreters.continuations.Continuations.*

object ContinuationsControlStructures {

  import scala.language.implicitConversions

  given Conversion[String, Id] = symbol => Id(symbol)
  given Conversion[Int, Num]   = n => Num(n)

  val pair: Fun   = Fun("l", Fun("r", Fun("pair", App(App("pair", "l"), "r"))))
  def first: Fun  = Fun("p", App("p", Fun("l", Fun("r", "l"))))
  def second: Fun = Fun("p", App("p", Fun("l", Fun("r", "r"))))

  def fst(p: KCFLAE): App                 = App(first, p)
  def snd(p: KCFLAE): App                 = App(second, p)
  def makePair(l: KCFLAE, r: KCFLAE): App = App(App(pair, l), r)

  // our version of `try/catch`
  /*// SOLUTION: placeholder
  def attempt(expr: KCFLAE, orElse: KCFLAE) = ???
   */
  //// SOLUTION: start
  // NOTE: try/catch in most languages install their handlers within the dynamic scope, while our implementation of continuations puts them on the static scope (bindCC puts them into the environment).
  // Thus, a `fail` within a function that is statically defined outside of the `attempt` but dynamically called within the extent of the `attempt` execution would not go to the exception handler (and instead abort interpretation with an unbound identifier error).
  // This is a fundamental limitation of using static scoping and we would likely need some other feature (such as state) to implement dynamically scoped exceptions (if not implementing dynamic scoping directly in our interpreter).
  // Though, one of the biggest criticisms of exceptions is exactly this dynamic nature.
  def attempt(expr: KCFLAE, orElse: KCFLAE): Let =
    Let(
      "result",
      BindCC("exceptionHandler", App(App(pair, Num(0)), expr)),
      If0(
        App(first, "result"), // when first is zero, we returned a good result, else an exception
        App(second, "result"),
        App(orElse, App(second, "result"))
      )
    )
  //// SOLUTION: end

  // our version of `throw`
  def fail(msg: KCFLAE): App = //// SOLUTION: start
    App("exceptionHandler", App(App(pair, Num(-1)), msg))
  //// SOLUTION: end

  def main(args: Array[String]): Unit = {

    val input = Num(11)

    println(interp(
      attempt(
        If0(Sub(input, Num(10)), Num(42), fail(Msg("not 10!"))),
        Fun("exception", Msg("handled"))
      )
    ))

    def fac(n: Int) =
      snd(
        doWhile(
          makePair(Num(n), Num(1)),
          Fun("(n, acc)", fst("(n, acc)")),
          Fun(
            "(n, acc)",
            makePair(
              Sub(App(first, "(n, acc)"), 1),
              Mult(App(first, "(n, acc)"), App(second, "(n, acc)"))
            )
          )
        )
      )

    println(interp(Add(fac(5), fac(3))))

  }

  // our version of `do … while`
  def doWhile(start: KCFLAE, condition: KCFLAE, expr: KCFLAE): Let = //// SOLUTION: start
    Let(
      "(state, k)",
      BindCC(
        "k",
        makePair(start, "k")
      ),
      Let(
        "next state",
        App(
          expr,
          fst("(state, k)")
        ),
        If0(
          App(condition, "next state"),
          "next state",
          App(
            snd("(state, k)"),
            makePair("next state", snd("(state, k)"))
          )
        )
      )
    )
  //// SOLUTION: end
}
