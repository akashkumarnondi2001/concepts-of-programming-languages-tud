package homework.assignment03functions.part2

import homework.assignment03functions.part2.definitions.FLABase.*
import homework.assignment03functions.part2.definitions.MFLABase.*

// --------------------------------------------
// --- MY CHANGES BELOW THIS LINE ---
// --------------------------------------------

object PreprocMultiarg {
  def preprocMultiarg(expr: MFLAExpr): FLAExpr = expr match {
    case MLNum(n)        => LNum(n)
    case MLAdd(lhs, rhs) => LAdd(preprocMultiarg(lhs), preprocMultiarg(rhs))
    case MLSub(lhs, rhs) => LSub(preprocMultiarg(lhs), preprocMultiarg(rhs))
    case MLId(name)      => LId(name)
    case MLLet(name, namedExpr, body) =>
      LLet(name, preprocMultiarg(namedExpr), preprocMultiarg(body))
    case MLFun(params, body) =>
      params match {
        case Nil => LFun("_", preprocMultiarg(body))
        case _   => params.foldRight(preprocMultiarg(body))((param, acc) => LFun(param, acc))
      }
    case MLApp(funExpr, args) =>
      args match {
        case Nil => LApp(preprocMultiarg(funExpr), LNum(0))
        case _   => args.foldLeft(preprocMultiarg(funExpr))((acc, arg) => LApp(acc, preprocMultiarg(arg)))
      }
  }
}
