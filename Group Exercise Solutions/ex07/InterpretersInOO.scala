package exercises.ex07objects

import interpreters.oo.ObjectOrientation.*
import interpreters.oo.ObjectOrientation.Basic.*

import scala.language.implicitConversions

/** Interpreters written in the OO language of the lecture (`ObjectOrientation.Basic`).
  *
  * The object language (Booleans, FLAE) is represented by objects: one class per kind of expression.
  * Instead of pattern matching on the expression, each class implements an `eval` method (dynamic dispatch).
  * Our OO language has no conditionals: all decisions must be made by dispatch.
  */
object InterpretersInOO {
  given Conversion[String, Id] = Id(_)
  given Conversion[Int, Num]   = Num(_)

  def field(name: String): Expr = GetField(This, name)

  /** Task 1: Booleans.
    *
    * Expressions: `True`, `False`, `Not(e)`, `And(lhs, rhs)`, `Or(lhs, rhs)`.
    * Values: objects of class `True` or `False`.
    * `Call(expr, "eval")` evaluates an expression.
    */
  val booleanClasses: Classes = //// SOLUTION: start
    Map(
      "True" -> Class(
        Nil,
        Map(
          "eval" -> Method(Nil, This),
          "not"  -> Method(Nil, New("False")),
          // the other operand is only evaluated if needed
          "and" -> Method(List("other"), Call("other", "eval")),
          "or"  -> Method(List("other"), This),
        )
      ),
      "False" -> Class(
        Nil,
        Map(
          "eval" -> Method(Nil, This),
          "not"  -> Method(Nil, New("True")),
          "and"  -> Method(List("other"), This),
          "or"   -> Method(List("other"), Call("other", "eval")),
        )
      ),
      "Not" -> Class(List("e"), Map("eval" -> Method(Nil, Call(Call(field("e"), "eval"), "not")))),
      "And" -> Class(
        List("lhs", "rhs"),
        Map("eval" -> Method(Nil, Call(Call(field("lhs"), "eval"), "and", field("rhs"))))
      ),
      "Or" -> Class(
        List("lhs", "rhs"),
        Map("eval" -> Method(Nil, Call(Call(field("lhs"), "eval"), "or", field("rhs"))))
      ),
    )
  //// SOLUTION: end

  /** Task 2: FLAE, with variables represented by de Bruijn indices.
    *
    * Expressions:
    *  - `Lit(n)` a number literal (`n` is a number of our OO language),
    *  - `Plus(lhs, rhs)`, `Times(lhs, rhs)`,
    *  - `Var(index)`: the variable bound `index` binders further out (`index` is `Zero`, `Succ(Zero)`, …),
    *  - `Bind(namedExpr, body)`: like `let`, `body` refers to the value of `namedExpr` as `Var(Zero)`,
    *  - `Lam(body)`: a function, `body` refers to the parameter as `Var(Zero)`,
    *  - `Ap(funExpr, argExpr)`: function application.
    *
    * Environments are lists of values (`Nil`, `Cons(head, tail)`), the innermost binding first.
    * Values are numbers of our OO language, or closures (objects).
    * `Call(expr, "eval", env)` evaluates an expression in an environment.
    */
  val flaeClasses: Classes = //// SOLUTION: start
    Map(
      "Nil"  -> Class(Nil, Map.empty),
      "Cons" -> Class(List("head", "tail"), Map.empty),
      // indices select an element from the environment
      "Zero" -> Class(Nil, Map("lookup" -> Method(List("env"), GetField("env", "head")))),
      "Succ" -> Class(
        List("pred"),
        Map("lookup" -> Method(List("env"), Call(field("pred"), "lookup", GetField("env", "tail"))))
      ),
      "Lit"  -> Class(List("n"), Map("eval" -> Method(List("env"), field("n")))),
      "Plus" -> Class(
        List("lhs", "rhs"),
        Map("eval" -> Method(List("env"), Add(Call(field("lhs"), "eval", "env"), Call(field("rhs"), "eval", "env"))))
      ),
      "Times" -> Class(
        List("lhs", "rhs"),
        Map("eval" -> Method(List("env"), Mult(Call(field("lhs"), "eval", "env"), Call(field("rhs"), "eval", "env"))))
      ),
      "Var"  -> Class(List("index"), Map("eval" -> Method(List("env"), Call(field("index"), "lookup", "env")))),
      "Bind" -> Class(
        List("namedExpr", "body"),
        Map("eval" -> Method(
          List("env"),
          Call(field("body"), "eval", New("Cons", Call(field("namedExpr"), "eval", "env"), "env"))
        ))
      ),
      "Lam"     -> Class(List("body"), Map("eval" -> Method(List("env"), New("Closure", field("body"), "env")))),
      "Closure" -> Class(
        List("body", "env"),
        Map("apply" -> Method(List("arg"), Call(field("body"), "eval", New("Cons", "arg", field("env")))))
      ),
      "Ap" -> Class(
        List("funExpr", "argExpr"),
        Map("eval" -> Method(
          List("env"),
          Call(Call(field("funExpr"), "eval", "env"), "apply", Call(field("argExpr"), "eval", "env"))
        ))
      ),
    )
  //// SOLUTION: end
}
