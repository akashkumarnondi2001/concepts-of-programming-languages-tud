package exercises.ex07objects

import interpreters.lambdacalculus.LambdaCalculus as LC
import interpreters.oo.ObjectOrientation as OO

/** Closure conversion: the lambda calculus compiled to the OO language.
  *
  * Every `Fun` becomes a generated class with one field per free variable of the function
  * and a single method `apply`. Creating the function becomes `new`, capturing the current values
  * of the free variables; applying it becomes a call of `apply`.
  * Within the body, the parameter is a variable and the captured variables are fields of `this`.
  *
  * The fields of a generated class are determined statically (lexical scope),
  * thus a fixed class table suffices, no first-class classes are needed.
  *
  * Note: `LambdaCalculus.interp` is call-by-name, while the OO interpreter is call-by-value.
  * Both agree on the result of terminating programs.
  */
object ClosureConversion {

  /** converts a closed lambda calculus expression, returns the converted expression and the generated classes */
  def convert(expr: LC.Expression): (OO.Expr, OO.Basic.Classes) =
      val converter = Converter()
      val converted = converter.convert(expr, Set.empty)
      (converted, converter.generated)

  class Converter {
    var generated: OO.Basic.Classes = Map.empty

    /** captured are variables that are fields of the current closure object */
    def convert(expr: LC.Expression, captured: Set[String]): OO.Expr = expr match {
      case LC.Id(name) => //// SOLUTION: start
        if captured.contains(name) then OO.GetField(OO.This, name) else OO.Id(name)
      //// SOLUTION: end

      case LC.App(funExpr, arg) => //// SOLUTION: start
        OO.Call(convert(funExpr, captured), "apply", convert(arg, captured))
      //// SOLUTION: end

      // HINT: use `LC.freeVariables`, and register the generated class in `generated`
      case fun @ LC.Fun(param, body) => //// SOLUTION: start
        val free = LC.freeVariables(fun).toList.sorted
        val name = s"Lambda${generated.size}"
        // reserve the name before converting the body, nested functions get the following names
        generated += name -> OO.Basic.Class(free, Map.empty)
        val apply = OO.Method(List(param), convert(body, free.toSet))
        generated += name -> OO.Basic.Class(free, Map("apply" -> apply))
        // capture the current values of the free variables
        OO.New(name, free.map(v => convert(LC.Id(v), captured))*)
      //// SOLUTION: end
    }
  }
}
