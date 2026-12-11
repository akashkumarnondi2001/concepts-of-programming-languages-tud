package homework.assignment03functions.part2.definitions

object MFLABase {

  /** MFLAE: multiple-argument functions, lets and arithmetic expressions */
  sealed trait MFLAExpr
  case class MLNum(n: Int)                                            extends MFLAExpr
  case class MLAdd(lhs: MFLAExpr, rhs: MFLAExpr)                      extends MFLAExpr
  case class MLSub(lhs: MFLAExpr, rhs: MFLAExpr)                      extends MFLAExpr
  case class MLLet(name: String, namedExpr: MFLAExpr, body: MFLAExpr) extends MFLAExpr
  case class MLId(name: String)                                       extends MFLAExpr
  case class MLFun(params: List[String], body: MFLAExpr)              extends MFLAExpr
  case class MLApp(funExpr: MFLAExpr, args: List[MFLAExpr])           extends MFLAExpr

}
