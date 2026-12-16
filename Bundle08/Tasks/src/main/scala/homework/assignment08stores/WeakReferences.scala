package homework.assignment08stores

import interpreters.memory.RootedEnv
import interpreters.memory.stores.{MarkAndSweepStore, Store}

object WeakMarkAndSweep {
  def apply(maxSize: Int): MarkAndSweepStore[WeakReferences.Value] =
    MarkAndSweepStore(maxSize, WeakReferences.locationsInValue, alwaysGc = false)
}

/** This expands the store based interpreter with “weak references”.
  * Like the first-class references of assignment 06, a weak reference points to the location of a variable,
  * but it does not prevent garbage collection of that location.
  */
object WeakReferences {

  sealed trait Expr
  case class Num(n: Int)                                       extends Expr
  case class Add(lhs: Expr, rhs: Expr)                         extends Expr
  case class Mult(lhs: Expr, rhs: Expr)                        extends Expr
  case class Let(name: String, namedExpr: Expr, body: Expr)    extends Expr
  case class Id(name: String)                                  extends Expr
  case class If0(test: Expr, posBody: Expr, negBody: Expr)     extends Expr
  case class Fun(param: String, body: Expr)                    extends Expr
  case class LetRec(name: String, namedExpr: Expr, body: Expr) extends Expr
  case class App(funExpr: Expr, argExpr: Expr)                 extends Expr
  case class Seqn(e1: Expr, e2: Expr)                          extends Expr
  case class SetId(id: String, valueExpr: Expr)                extends Expr
  case class WeakRef(name: String)                             extends Expr
  case class TryDeref(refExpr: Expr, fallbackExpr: Expr)       extends Expr

  type Location = Int
  type Env      = Map[String, Location]

  case class Closure(param: String, body: Expr, env: Env)
  case class WeakReference(location: Location)

  type Value = Num | Closure | WeakReference

  def locationsInValue(v: Value): Set[Location] = v match {
    case Num(_)             => Set()
    case Closure(_, _, env) => env.values.toSet
    // BEGIN MODIFICATION
    case WeakReference(_)   => Set.empty
    // END MODIFICATION

  }

  /* In our interpreter, the stack of environments is only implicitly
   * available on the stack of the meta-language. To reify the call-
   * stack we need to make it explicit. We do so by constructing the
   * stack explicitly encoded in the `RootedEnv`
   */
  def interp(
      expr: Expr,
      env: RootedEnv,
      store: Store[Value]
  ): (Value, Store[Value]) = {

    def binOp(lhs: Expr, rhs: Expr, combine: (Int, Int) => Int): (Value, Store[Value]) =
        val (lv, s1) = interp(lhs, env, store)
        val (rv, s2) = interp(rhs, env, s1)
        (lv, rv) match {
          case (Num(m), Num(n)) => (Num(combine(m, n)), s2)
          case _                => sys.error(s"Can do arthmetic with numbers, but got $lhs and $rhs")
        }

    expr match {

      case Num(n) => (Num(n), store)

      case Add(lhs, rhs)  => binOp(lhs, rhs, _ + _)
      case Mult(lhs, rhs) => binOp(lhs, rhs, _ * _)

      case Let(boundId, namedExpr, boundBody) =>
        val (namedVal, s1) = interp(namedExpr, env, store)
        val (newLoc, s2)   = s1.allocate(namedVal, env.roots)
        val newEnv         = env + (boundId -> newLoc)
        interp(boundBody, newEnv, s2)

      case Id(name) => (store.lookup(env(name)), store)

      case Fun(arg, body) => (Closure(arg, body, env.dict), store)

      case If0(testExpr, thenExpr, elseExpr) =>
        val (testV, s1) = interp(testExpr, env, store)
        testV match {
          case Num(n) =>
            if n == 0 then interp(thenExpr, env, s1)
            else interp(elseExpr, env, s1)
          case _ => sys.error("can only test numbers, but got: " + testV)
        }

      /** In our stateful language, we do not require mutation from the
        * host language to implement cyclic environments.
        */
      case LetRec(boundId, namedExpr, boundBody) =>
        val (newLoc, s2)          = store.allocate(Num(0), env.roots)
        val extEnv                = env + (boundId -> newLoc)
        val (namedVal, bodyStore) = interp(namedExpr, extEnv, s2)
        interp(boundBody, extEnv, bodyStore.update(newLoc, namedVal))

      case App(funExpr, argExpr) =>
        val (funV, funStore) = interp(funExpr, env, store)
        val (argV, argStore) = interp(argExpr, env, funStore)
        funV match {
          case Closure(fParam, fBody, fEnv) =>
            val (newLoc, resStore) = argStore.allocate(argV, env.roots)
            interp(fBody, env.replace(fEnv.updated(fParam, newLoc)), resStore)
          case _ => sys.error(s"can only apply functions, but got: $funV")
        }

      case Seqn(e1, e2) =>
        val (l1, s1) = interp(e1, env, store)
        interp(e2, env, s1)

      case SetId(id, valExpr) =>
        val (value, s1) = interp(valExpr, env, store)
        (value, s1.update(env(id), value))

      // BEGIN MODIFICATION
      case WeakRef(name) =>
        val loc = env.dict.getOrElse(name, sys.error(s"Unbound identifier in WeakRef: $name"))
        (WeakReference(loc), store)

      case TryDeref(refExpr, fallbackExpr) =>
        val (refVal, s1) = interp(refExpr, env, store)
        refVal match {
          case WeakReference(loc) =>
            scala.util.Try(s1.lookup(loc)).toOption match {
              case Some(value) => (value, s1)
              case None        => interp(fallbackExpr, env, s1)
            }
          case _ => sys.error(s"Expected WeakReference in TryDeref, but got: $refVal")
        }
      // END MODIFICATION

    }
  }
}
