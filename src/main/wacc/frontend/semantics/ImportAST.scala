package wacc.frontend._import

import wacc.frontend.syntax._

sealed trait GeneralFun

// These are functions that are imported
case class ExternalFun(
    retT: SynType,
    name: Id,
    params: List[Parameter],
    body: Stmts
)(val pos: (Int, Int))
    extends GeneralFun

case class Program(fs: List[GeneralFun], main: Stmts)(val pos: (Int, Int))

case class Fun(
    isPublic: Boolean,
    retT: SynType,
    name: Id,
    params: List[Parameter],
    body: Stmts
)(val pos: (Int, Int))
    extends GeneralFun
