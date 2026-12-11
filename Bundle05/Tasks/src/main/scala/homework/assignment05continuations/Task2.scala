package homework.assignment05continuations

object Task2 {
  sealed trait Expr
  case class Bool(v: Boolean)                            extends Expr
  case class Not(expr: Expr)                             extends Expr
  case class And(lhs: Expr, rhs: Expr)                   extends Expr
  case class Or(lhs: Expr, rhs: Expr)                    extends Expr
  case class If(testE: Expr, thenE: Expr, elseE: Expr)   extends Expr
  case class Let(name: String, namedE: Expr, body: Expr) extends Expr
  case class Id(name: String)                            extends Expr
  case class Fun(param: String, body: Expr)              extends Expr
  case class App(funExpr: Expr, arg: Expr)               extends Expr

  case class Closure(param: String, body: Expr, env: Env)

  type Value = Bool | Closure

  type Env = Map[String, Value]

  def interp(expr: Expr, env: Env, k: Value => Nothing): Nothing = expr match {
    case b @ Bool(_) => k(b)

    case Not(e) =>
      interp(
        e,
        env,
        {
          case Bool(v) => k(Bool(!v))
          case other   => sys.error(s"Expected Bool in Not, but got: $other")
        }
      )

    case And(lhs, rhs) =>
      interp(
        lhs,
        env,
        {
          case Bool(lv) =>
            interp(
              rhs,
              env,
              {
                case Bool(rv) => k(Bool(lv && rv))
                case other    => sys.error(s"Expected Bool on RHS of And, but got: $other")
              }
            )
          case other => sys.error(s"Expected Bool on LHS of And, but got: $other")
        }
      )

    case Or(lhs, rhs) =>
      interp(
        lhs,
        env,
        {
          case Bool(lv) =>
            interp(
              rhs,
              env,
              {
                case Bool(rv) => k(Bool(lv || rv))
                case other    => sys.error(s"Expected Bool on RHS of Or, but got: $other")
              }
            )
          case other => sys.error(s"Expected Bool on LHS of Or, but got: $other")
        }
      )

    case If(testE, thenE, elseE) =>
      interp(
        testE,
        env,
        {
          case Bool(true)  => interp(thenE, env, k)
          case Bool(false) => interp(elseE, env, k)
          case other       => sys.error(s"Expected Bool in If condition, but got: $other")
        }
      )

    case Let(name, namedE, body) =>
      interp(namedE, env, namedV => interp(body, env + (name -> namedV), k))

    case Id(name) =>
      k(env.getOrElse(name, sys.error(s"Unbound identifier: $name")))

    case Fun(param, body) =>
      k(Closure(param, body, env))

    case App(funExpr, arg) =>
      interp(
        funExpr,
        env,
        {
          case Closure(param, body, fEnv) =>
            interp(arg, env, argV => interp(body, fEnv + (param -> argV), k))
          case other => sys.error(s"Expected Closure in App, but got: $other")
        }
      )
  }

}
