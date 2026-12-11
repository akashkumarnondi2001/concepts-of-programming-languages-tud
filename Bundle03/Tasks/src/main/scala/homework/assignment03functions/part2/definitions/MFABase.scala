package homework.assignment03functions.part2.definitions

object MFABase {

  /** MFAE: multiple-argument functions and arithmetic expressions */
  sealed trait MFAExpr
  case class MNum(n: Int)                                extends MFAExpr
  case class MAdd(lhs: MFAExpr, rhs: MFAExpr)            extends MFAExpr
  case class MSub(lhs: MFAExpr, rhs: MFAExpr)            extends MFAExpr
  case class MId(name: String)                           extends MFAExpr
  case class MFun(params: List[String], body: MFAExpr)   extends MFAExpr
  case class MApp(funExpr: MFAExpr, args: List[MFAExpr]) extends MFAExpr

  def substMultiarg(expr: MFAExpr, substId: String, value: MFAExpr): MFAExpr = expr match {
    case MNum(n) =>
      expr
    case MAdd(lhs, rhs) =>
      MAdd(substMultiarg(lhs, substId, value), substMultiarg(rhs, substId, value))
    case MSub(lhs, rhs) =>
      MSub(substMultiarg(lhs, substId, value), substMultiarg(rhs, substId, value))
    case MId(name) =>
      if substId == name then value
      else expr
    case MFun(args, body) =>
      if args.contains(substId) then expr
      else MFun(args, substMultiarg(body, substId, value))
    case MApp(funExpr, argsExpr) =>
      MApp(substMultiarg(funExpr, substId, value), argsExpr map (substMultiarg(_, substId, value)))
  }

  def interpMultiarg(expr: MFAExpr): MFAExpr = expr match {
    case MNum(n)                 => expr
    case MFun(arg, body)         => expr
    case MId(name)               => sys.error("found unbound id " + name)
    case MAdd(lhs, rhs)          => MNum(fromMNum(interpMultiarg(lhs)) + fromMNum(interpMultiarg(rhs)))
    case MSub(lhs, rhs)          => MNum(fromMNum(interpMultiarg(lhs)) - fromMNum(interpMultiarg(rhs)))
    case MApp(funExpr, argsExpr) => interpMultiarg(funExpr) match {
        case MFun(params, body) =>
          val substBody = (params zip argsExpr).foldLeft(body) {
            case (oldBody, (argName, argExpr)) => substMultiarg(oldBody, argName, interpMultiarg(argExpr))
          }
          interpMultiarg(substBody)
        case _ => sys.error("Can only handle function expressions")
      }
  }

  def fromMNum(expr: MFAExpr): Int = expr match {
    case num: MNum => num.n
    case _         => sys.error("Can only handle numbers")
  }

}
