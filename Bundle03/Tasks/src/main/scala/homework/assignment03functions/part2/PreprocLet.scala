package homework.assignment03functions.part2

import homework.assignment03functions.part2.definitions.FABase.*
import homework.assignment03functions.part2.definitions.FLABase.*

// --------------------------------------------
// --- MY CHANGES BELOW THIS LINE ---
// --------------------------------------------

object PreprocLet {
  def preprocLet(expr: FLAExpr): FAExpr = expr match {
    case LNum(n)        => Num(n)
    case LAdd(lhs, rhs) => Add(preprocLet(lhs), preprocLet(rhs))
    case LSub(lhs, rhs) => Sub(preprocLet(lhs), preprocLet(rhs))
    case LId(name)      => Id(name)
    case LFun(param, body) =>
      Fun(param, preprocLet(body))
    case LApp(funExpr, arg) =>
      App(preprocLet(funExpr), preprocLet(arg))
    case LLet(name, namedExpr, body) =>
      App(Fun(name, preprocLet(body)), preprocLet(namedExpr))
  }
}
