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
  val booleanClasses: Classes = ???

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
  val flaeClasses: Classes = ???

}
