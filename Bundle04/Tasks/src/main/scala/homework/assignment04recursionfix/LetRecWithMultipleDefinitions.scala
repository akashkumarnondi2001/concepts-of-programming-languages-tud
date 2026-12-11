package homework.assignment04recursionfix

object LetRecWithMultipleDefinitions {

  class Box[V](var value: V)

  sealed trait Expr
  case class Num(n: Int)                                    extends Expr
  case class Add(lhs: Expr, rhs: Expr)                      extends Expr
  case class Sub(lhs: Expr, rhs: Expr)                      extends Expr
  case class Mult(lhs: Expr, rhs: Expr)                     extends Expr
  case class Let(name: String, namedExpr: Expr, body: Expr) extends Expr
  case class Id(name: String)                               extends Expr
  case class Fun(param: String, body: Expr)                 extends Expr
  case class If0(test: Expr, posBody: Expr, negBody: Expr)  extends Expr

  // BEGIN MODIFICATION
  case class LetRec(bindings: List[(String, Expr)], body: Expr) extends Expr
  // END MODIFICATION
  case class App(funExpr: Expr, argExpr: Expr)                 extends Expr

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
      interp(boundBody, env + (boundId -> Box(interp(namedExpr, env))))

    case Id(name) => env(name).value

    case Fun(arg, body) => Closure(arg, body, env)

        // BEGIN MODIFICATION
    case LetRec(bindings, boundBody) =>
      val boxes  = bindings.map { case (id, _) => id -> Box[Value](Num(-42)) }
      val recEnv = env ++ boxes
      bindings.zip(boxes).foreach { case ((_, namedExpr), (_, box)) =>
        box.value = interp(namedExpr, recEnv)
      }
      interp(boundBody, recEnv)
    // END MODIFICATION

    case App(funExpr, argExpr) =>
      val funV = interp(funExpr, env)
      funV match {
        case Closure(fParam, fBody, fEnv) =>
          interp(fBody, fEnv + (fParam -> Box(interp(argExpr, env))))
        case _ => sys.error("can only apply functions, but got: " + funV)
      }
  }
}
