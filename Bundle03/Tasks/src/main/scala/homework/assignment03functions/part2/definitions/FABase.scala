package homework.assignment03functions.part2.definitions

object FABase {

  /** FAE: functions and arithmetic expressions */
  sealed trait FAExpr
  case class Num(n: Int)                       extends FAExpr
  case class Add(lhs: FAExpr, rhs: FAExpr)     extends FAExpr
  case class Sub(lhs: FAExpr, rhs: FAExpr)     extends FAExpr
  case class Id(name: String)                  extends FAExpr
  case class Fun(param: String, body: FAExpr)  extends FAExpr
  case class App(funExpr: FAExpr, arg: FAExpr) extends FAExpr

  def subst(expr: FAExpr, substId: String, value: FAExpr): FAExpr = expr match {
    case Num(n) =>
      expr
    case Add(lhs, rhs) =>
      Add(subst(lhs, substId, value), subst(rhs, substId, value))
    case Sub(lhs, rhs) =>
      Sub(subst(lhs, substId, value), subst(rhs, substId, value))
    case Id(name) =>
      if substId == name then value
      else expr
    case Fun(arg, body) =>
      if arg == substId then expr
      else Fun(arg, subst(body, substId, value))
    case App(funExpr, argExpr) =>
      App(subst(funExpr, substId, value), subst(argExpr, substId, value))
  }

  def interp(expr: FAExpr): FAExpr = expr match {
    case Num(n)                => expr
    case Fun(arg, body)        => expr
    case Id(name)              => sys.error("found unbound id " + name)
    case Add(lhs, rhs)         => Num(fromNum(interp(lhs)) + fromNum(interp(rhs)))
    case Sub(lhs, rhs)         => Num(fromNum(interp(lhs)) - fromNum(interp(rhs)))
    case App(funExpr, argExpr) => interp(funExpr) match {
        case Fun(param, body) => interp(subst(body, param, interp(argExpr)))
        case _                => sys.error("Can only handle function expressions")
      }
  }

  def fromNum(expr: FAExpr): Int = expr match {
    case n: Num => n.n
    case _      => sys.error("can only handle numbers")
  }

}
