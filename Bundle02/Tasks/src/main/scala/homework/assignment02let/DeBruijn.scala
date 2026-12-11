package homework.assignment02let

object DeBruijn {
  sealed trait ExprDB
  case class NumDB(n: Int)                          extends ExprDB
  case class AddDB(lhs: ExprDB, rhs: ExprDB)        extends ExprDB
  case class SubDB(lhs: ExprDB, rhs: ExprDB)        extends ExprDB
  case class LetDB(namedExpr: ExprDB, body: ExprDB) extends ExprDB
  case class RefDB(n: Int)                          extends ExprDB

  sealed trait Expr
  case class Num(n: Int)                                       extends Expr
  case class Add(lhs: Expr, rhs: Expr)                         extends Expr
  case class Sub(lhs: Expr, rhs: Expr)                         extends Expr
  case class Let(boundId: String, namedExpr: Expr, body: Expr) extends Expr
  case class Id(name: String)                                  extends Expr

  // --------------------------------------------
  // --- PUT ALL YOUR CHANGES BELOW THIS LINE ---
  // --------------------------------------------
  
  def convert(expr: Expr, subs: List[String] = List()): ExprDB = expr match {
    case Num(n)        => NumDB(n)
    case Add(lhs, rhs) => AddDB(convert(lhs, subs), convert(rhs, subs))
    case Sub(lhs, rhs) => SubDB(convert(lhs, subs), convert(rhs, subs))

    case Let(boundId, namedExpr, body) =>
      val convNamed = convert(namedExpr, subs)
      val convBody  = convert(body, boundId :: subs)
      LetDB(convNamed, convBody)

    case Id(name) =>
      val idx = subs.indexOf(name)
      if (idx == -1) sys.error(s"Free identifier: $name")
      RefDB(idx)
  }

  def interp(expr: ExprDB, subs: List[Int] = List()): Int = expr match {
    case NumDB(n)        => n
    case AddDB(lhs, rhs) => interp(lhs, subs) + interp(rhs, subs)
    case SubDB(lhs, rhs) => interp(lhs, subs) - interp(rhs, subs)

    case LetDB(namedExpr, body) =>
      val v = interp(namedExpr, subs)
      interp(body, v :: subs)

    case RefDB(n) =>
      if (n >= 0 && n < subs.length) subs(n)
      else sys.error(s"Runtime evaluation index error: $n")
  }
}
