package homework.assignment04recursionfix

import interpreters.recursion.Box

// ===========================
// My changes below here
// ===========================
object TranslateToFixTask {

  import TranslateToFixInterpreter.*

  import scala.language.implicitConversions

  // Z combinator
  def Z: Expr = {
    val inner = Fun("x", App("f", Fun("v", App(App("x", "x"), "v"))))
    Fun("f", App(inner, inner))
  }

  def translate2Fix(e: Expr): Expr = e match {
    case LetRec(name, namedExpr, body) =>
      Let(name, App(Z, Fun(name, translate2Fix(namedExpr))), translate2Fix(body))
    case num @ Num(_)                => num
    case id @ Id(_)                  => id
    case Add(lhs, rhs)               => Add(translate2Fix(lhs), translate2Fix(rhs))
    case Sub(lhs, rhs)               => Sub(translate2Fix(lhs), translate2Fix(rhs))
    case Mult(lhs, rhs)              => Mult(translate2Fix(lhs), translate2Fix(rhs))
    case If0(test, posBody, negBody) => If0(translate2Fix(test), translate2Fix(posBody), translate2Fix(negBody))
    case Let(name, namedExpr, body)  => Let(name, translate2Fix(namedExpr), translate2Fix(body))
    case Fun(param, body)            => Fun(param, translate2Fix(body))
    case App(funExpr, argExpr)       => App(translate2Fix(funExpr), translate2Fix(argExpr))
  }
}

// ===========================
// What follows is the standard interpreter. Do not change.
// ===========================

object TranslateToFixInterpreter {

  import scala.language.implicitConversions
  given Conversion[String, Id] = symbol => Id(symbol)
  given Conversion[Int, Num]   = n => Num(n)

  sealed trait Expr
  case class Num(n: Int)                                       extends Expr
  case class Add(lhs: Expr, rhs: Expr)                         extends Expr
  case class Sub(lhs: Expr, rhs: Expr)                         extends Expr
  case class Mult(lhs: Expr, rhs: Expr)                        extends Expr
  case class Let(name: String, namedExpr: Expr, body: Expr)    extends Expr
  case class Id(name: String)                                  extends Expr
  case class Fun(param: String, body: Expr)                    extends Expr
  case class If0(test: Expr, posBody: Expr, negBody: Expr)     extends Expr
  case class LetRec(name: String, namedExpr: Expr, body: Expr) extends Expr
  case class App(funExpr: Expr, argExpr: Expr)                 extends Expr

// Scala has mutable and immutable maps, this is the common supertype that can store both.
// We use this to mostly keep immutable reasoning, but cheat for recursion and just mutate the map.
  type Env = Map[String, Box[Value]]
  case class Closure(param: String, body: Expr, env: Env)

  type Value = Num | Closure

// Arithmetic expressions are exactly one of these cases
  type AE = Num | Sub | Add | Mult | If0

  def binOp(lhs: Expr, rhs: Expr, env: Env, combine: (Int, Int) => Int): Num =
      val lv = interp(lhs, env)
      val rv = interp(rhs, env)
      (lv, rv) match {
        case (Num(m), Num(n)) => Num(combine(m, n))
        case _                => sys.error(s"Can do arthmetic with numbers, but got $lhs and $rhs")
      }

  def interpAE(expr: AE, env: Env): Value | Num =
    expr match {
      case num @ Num(_)                => num
      case Add(lhs, rhs)               => binOp(lhs, rhs, env, _ + _)
      case Sub(lhs, rhs)               => binOp(lhs, rhs, env, _ - _)
      case Mult(lhs, rhs)              => binOp(lhs, rhs, env, _ * _)
      case If0(test, posBody, negBody) =>
        if interp(test, env) == Num(0)
        then interp(posBody, env)
        else interp(negBody, env)
    }

  def interp(expr: Expr, env: Env = Map()): Value = expr match {

    case other: AE => interpAE(other, env)

    case Let(boundId, namedExpr, boundBody) =>
      interp(boundBody, env concat Map(boundId -> Box.Immutable(interp(namedExpr, env))))

    case Id(name) => env(name).value

    case Fun(arg, body) => Closure(arg, body, env)

    case LetRec(boundId, namedExpr, boundBody) =>
      val mutableBox = Box.Mutable[Value](Num(-42))
      val recEnv     = env + (boundId -> mutableBox)
      val namedValue = interp(namedExpr, recEnv)
      mutableBox.value = namedValue
      interp(boundBody, recEnv)

    case App(funExpr, argExpr) =>
      val funV = interp(funExpr, env)
      funV match {
        case Closure(fParam, fBody, fEnv) =>
          interp(fBody, fEnv + (fParam -> Box.Immutable(interp(argExpr, env))))
        case _ => sys.error("can only apply functions, but got: " + funV)
      }
  }
}
