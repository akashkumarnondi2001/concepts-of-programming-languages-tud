package homework.assignment03functions.part2.definitions

object FLABase {

  /** FLAE: functions, let and arithmetic expressions */
  sealed trait FLAExpr
  case class LNum(n: Int)                                          extends FLAExpr
  case class LAdd(lhs: FLAExpr, rhs: FLAExpr)                      extends FLAExpr
  case class LSub(lhs: FLAExpr, rhs: FLAExpr)                      extends FLAExpr
  case class LLet(name: String, namedExpr: FLAExpr, body: FLAExpr) extends FLAExpr
  case class LId(name: String)                                     extends FLAExpr
  case class LFun(param: String, body: FLAExpr)                    extends FLAExpr
  case class LApp(funExpr: FLAExpr, arg: FLAExpr)                  extends FLAExpr

  def substLet(expr: FLAExpr, substId: String, value: FLAExpr): FLAExpr = expr match {
    case LNum(n) =>
      expr
    case LAdd(lhs, rhs) =>
      LAdd(substLet(lhs, substId, value), substLet(rhs, substId, value))
    case LSub(lhs, rhs) =>
      LSub(substLet(lhs, substId, value), substLet(rhs, substId, value))
    case LId(name) =>
      if substId == name then value
      else expr
    case LFun(arg, body) =>
      if arg == substId then expr
      else LFun(arg, substLet(body, substId, value))
    case LApp(funExpr, argExpr) =>
      LApp(substLet(funExpr, substId, value), substLet(argExpr, substId, value))
    case LLet(boundId, namedExpr, boundBody) =>
      val substNamedExpr = substLet(namedExpr, substId, value)
      val substBoundBody =
        if boundId == substId then boundBody
        else substLet(boundBody, substId, value)
      LLet(boundId, substNamedExpr, substBoundBody)
  }

  def interpLet(expr: FLAExpr): FLAExpr = expr match {
    case LNum(n)                => expr
    case LFun(arg, body)        => expr
    case LId(name)              => sys.error("found unbound id " + name)
    case LAdd(lhs, rhs)         => LNum(fromLNum(interpLet(lhs)) + fromLNum(interpLet(rhs)))
    case LSub(lhs, rhs)         => LNum(fromLNum(interpLet(lhs)) - fromLNum(interpLet(rhs)))
    case LApp(funExpr, argExpr) => interpLet(funExpr) match {
        case LFun(param, body) =>
          interpLet(substLet(body, param, interpLet(argExpr)))
        case _ =>
          sys.error("Can only handle function expressions")
      }
    case LLet(boundId, namedExpr, boundBody) =>
      interpLet(substLet(boundBody, boundId, interpLet(namedExpr)))
  }

  def fromLNum(expr: FLAExpr): Int = expr match {
    case num: LNum => num.n
    case _         => sys.error("Can only handle numbers")
  }

}
