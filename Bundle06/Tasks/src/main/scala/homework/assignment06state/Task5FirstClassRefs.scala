package homework.assignment06state

import scala.language.implicitConversions

object Task5FirstClassRefs {

  sealed trait Expr
  case class Num(n: Int)                                    extends Expr
  case class Add(lhs: Expr, rhs: Expr)                      extends Expr
  case class Let(name: String, namedExpr: Expr, body: Expr) extends Expr
  case class Id(name: String)                               extends Expr
  case class If0(test: Expr, posBody: Expr, negBody: Expr)  extends Expr
  case class Fun(param: String, body: Expr)                 extends Expr
  case class App(funExpr: Expr, argExpr: Expr)              extends Expr
  case class Seqn(e1: Expr, e2: Expr)                       extends Expr
  case class SetId(id: String, valueExpr: Expr)             extends Expr
  case class Ref(name: String)                              extends Expr
  case class SetRef(refExpr: Expr, valueExpr: Expr)         extends Expr
  case class GetRef(refExpr: Expr)                          extends Expr

  type Location = Int

  type Env = Map[String, Location]

  case class Reference(location: Location)
  case class Closure(param: String, body: Expr, env: Env)

  type Value = Num | Closure | Reference

  type Store = Map[Location, Value]

  def nextLocation(store: Store): Location = store.keys.maxOption.getOrElse(0) + 1

  def interp(expr: Expr): (Value, Store) = interp(expr, Map.empty, Map.empty)

  def interp(
      expr: Expr,
      env: Env,
      store: Store
  ): (Value, Store) = expr match {

    case Num(n) => (Num(n), store)

    case Add(lhs, rhs) =>
      val (lv, s1) = interp(lhs, env, store)
      val (rv, s2) = interp(rhs, env, s1)
      (lv, rv) match {
        case (Num(m), Num(n)) => (Num(m + n), s2)
        case _                => sys.error(s"Can only do arithmetic with numbers, but got $lhs and $rhs")
      }

    case Let(boundId, namedExpr, boundBody) =>
      val (namedVal, s1) = interp(namedExpr, env, store)
      val newLoc         = nextLocation(s1)
      interp(boundBody, env + (boundId -> newLoc), s1 + (newLoc -> namedVal))

    case Id(name) => (store(env(name)), store)

    case Fun(arg, body) => (Closure(arg, body, env), store)

    case If0(testExpr, thenExpr, elseExpr) =>
      val (testV, s1) = interp(testExpr, env, store)
      testV match {
        case Num(n) =>
          if n == 0 then interp(thenExpr, env, s1)
          else interp(elseExpr, env, s1)
        case _ => sys.error("can only test numbers, but got: " + testV)
      }

    case App(funExpr, argExpr) =>
      val (funV, funStore) = interp(funExpr, env, store)
      val (argV, argStore) = interp(argExpr, env, funStore)
      funV match {
        case Closure(fParam, fBody, fEnv) =>
          val newLoc = nextLocation(argStore)
          interp(fBody, fEnv + (fParam -> newLoc), argStore + (newLoc -> argV))
        case _ => sys.error("can only apply functions, but got: " + funV)
      }

    case Seqn(e1, e2) =>
      val (_, s1) = interp(e1, env, store)
      interp(e2, env, s1)

    case SetId(id, valExpr) =>
      val (value, s1) = interp(valExpr, env, store)
      (value, s1 + (env(id) -> value))

    // BEGIN MODIFICATION
    case Ref(name) =>
      val loc = env.getOrElse(name, sys.error(s"Unbound identifier in Ref: $name"))
      (Reference(loc), store)

    case SetRef(refExpr, valueExpr) =>
      val (refVal, s1)   = interp(refExpr, env, store)
      val (newValue, s2) = interp(valueExpr, env, s1)
      refVal match {
        case Reference(loc) => (newValue, s2 + (loc -> newValue))
        case _              => sys.error(s"Expected Reference in SetRef, but got: $refVal")
      }

    case GetRef(refExpr) =>
      val (refVal, s1) = interp(refExpr, env, store)
      refVal match {
        case Reference(loc) => (s1(loc), s1)
        case _              => sys.error(s"Expected Reference in GetRef, but got: $refVal")
      }
    // END MODIFICATION
  }
}
