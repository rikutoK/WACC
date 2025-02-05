package wacc.semantics



// def check(e: Expr, c: Constraint)(using TypeCheckerCtx[?]): (Option[SemType], TypedExpr) = e match {
//     case Expr.Str(s) => ???
// }

// // def check(ref: Expr.Ref, c: Constraint)(using ctx: TypeCheckerCtx[?]): (Option[SemType], TypedExpr) = e match {
// //     case Expr.Str(s) => ???
// // }


// def mostSpecific(t1: Option[Type], t2: Option[Type]): Type = (t1, t2) match {
//     case (Some(?), Some(t)) => t
//     case (Some(t), _) = t
//     case (None, t) => t.getOrElse(?)
// }

// class TypeCheckerCtx[C](typeInfo: TypeInfo, errs: mutable.Builder[Error, C]) {
//     def errors: C = errs.result()

//     def typeOf(v: String): KnownType = typeInfo.varTypes(v)
    
//     def error(err: Error) = {
//         errs += err
//         None
//     }
// }

// class TypeInfo(val varTypes: Map[String, KnownType])

// enum Constraint {
//     case Is(refType: Type)
//     case IsNumeric
// }

// object Constraint {
//     val Uncontrainted = Is(?)
//     val IsArray = Is(KnownType.Array(?))
// }