package wacc.backend.codegen

import scala.collection.mutable.ListBuffer

enum AbbrevCode(val v: Int) extends Uleb128Enum {
    case CompilationUnit extends AbbrevCode(0x1)
    case Function extends AbbrevCode(0x2)
    case ExternalFunction extends AbbrevCode(0x3)
    case Variable extends AbbrevCode(0x4)
    case BaseType extends AbbrevCode(0x5)
    case ArrayType extends AbbrevCode(0x6)
    case SubrangeType extends AbbrevCode(0x7)
    case StructureType extends AbbrevCode(0x8)
    case Member extends AbbrevCode(0x9)
    case FormalParamter extends AbbrevCode(0x10)
}

class Abbreviation(
    code: AbbrevCode,
    tag: TagEncoding,
    has_children: Boolean,
    debugAbbrevParams: (Attribute, FormEncoding)*
) {
    val symbols: ListBuffer[Instruction] = ListBuffer[Instruction](
      code,
      tag,
      has_children
    ) ++ debugAbbrevParams.foldLeft(ListBuffer.empty[Instruction])((acc, param) =>
        acc ++ ListBuffer[Instruction](
          param._1,
          param._2
        )
    ) ++ ListBuffer[Instruction](
      Dbg_Byte(0x0),
      Dbg_Byte(0x0)
    )
}

case object CompileUnitAbbrev
    extends Abbreviation(
      AbbrevCode.CompilationUnit,
      TagEncoding.CompileUnit,
      has_children = true,
      (Attribute.Producer, FormEncoding.Strp),
      (Attribute.Language, FormEncoding.Data1),
      (Attribute.Name, FormEncoding.LineStrp),
      (Attribute.CompDir, FormEncoding.LineStrp),
      (Attribute.LowPC, FormEncoding.Addr),
      (Attribute.HighPC, FormEncoding.Data8),
      (Attribute.StmtList, FormEncoding.SecOffset)
    )

case object FunctionAbbrev
    extends Abbreviation(
      AbbrevCode.Function,
      TagEncoding.SubProgram,
      has_children = true,
      (Attribute.External, FormEncoding.FlagPresent), // implicit parameter
      (Attribute.Name, FormEncoding.Strp),
      (Attribute.DeclFile, FormEncoding.Data1),
      (Attribute.DeclLine, FormEncoding.Data1),
      (Attribute.DeclColumn, FormEncoding.Data1),
      (Attribute.Type, FormEncoding.Ref4),
      (Attribute.LowPC, FormEncoding.Addr),
      (Attribute.HighPC, FormEncoding.Data8),
      (Attribute.FrameBase, FormEncoding.ExprLoc)
      // Attribute Call All Tail Calls
      // (Attribute.Sibling, FormEncoding.Ref4)
    )

case object VariableAbbrev
    extends Abbreviation(
      AbbrevCode.Variable,
      TagEncoding.Variable,
      has_children = false,
      (Attribute.Name, FormEncoding.Strp),
      (Attribute.DeclFile, FormEncoding.Data1),
      (Attribute.DeclLine, FormEncoding.Data1),
      (Attribute.DeclColumn, FormEncoding.Data1),
      (Attribute.Type, FormEncoding.Ref4),
      (Attribute.Location, FormEncoding.ExprLoc)
    )

case object BaseTypeAbbrev
    extends Abbreviation(
      AbbrevCode.BaseType,
      TagEncoding.BaseType,
      has_children = false,
      (Attribute.ByteSize, FormEncoding.Data1),
      (Attribute.Encoding, FormEncoding.Data1),
      (Attribute.Name, FormEncoding.Strp)
    )

case object ArrayTypeAbbrev
    extends Abbreviation(
      AbbrevCode.ArrayType,
      TagEncoding.ArrayType,
      has_children = true,
      (Attribute.Type, FormEncoding.Ref4)
    )

case object SubrangeTypeAbbrev
    extends Abbreviation(
      AbbrevCode.SubrangeType,
      TagEncoding.SubrangeType,
      has_children = false,
      (Attribute.Type, FormEncoding.Ref4),
      (Attribute.UpperBound, FormEncoding.Data1)
    )

case object StructureTypeAbbrev
    extends Abbreviation(
      AbbrevCode.StructureType,
      TagEncoding.StructureType,
      has_children = true,
      (Attribute.Name, FormEncoding.Strp),
      (Attribute.ByteSize, FormEncoding.Data1),
      (Attribute.DeclFile, FormEncoding.Data1),
      (Attribute.DeclLine, FormEncoding.Data1),
      (Attribute.DeclColumn, FormEncoding.Data1)
      // (Attribute.Sibling, FormEncoding.Ref4),
    )

case object MemberAbbrev
    extends Abbreviation(
      AbbrevCode.Member,
      TagEncoding.Member,
      has_children = false,
      (Attribute.Name, FormEncoding.Strp), // TODO: check if necessary
      (Attribute.DeclFile, FormEncoding.Data1),
      (Attribute.DeclLine, FormEncoding.Data1),
      (Attribute.DeclColumn, FormEncoding.Data1),
      (Attribute.Type, FormEncoding.Ref4),
      (Attribute.DataMemberLocation, FormEncoding.Data1)
    )

case object FormalParameterAbbrev
    extends Abbreviation(
      AbbrevCode.FormalParamter,
      TagEncoding.FormalParameter,
      has_children = false,
      (Attribute.Name, FormEncoding.Strp),
      (Attribute.DeclFile, FormEncoding.Data1),
      (Attribute.DeclLine, FormEncoding.Data1),
      (Attribute.DeclColumn, FormEncoding.Data1),
      (Attribute.Type, FormEncoding.Ref4),
      (Attribute.Location, FormEncoding.ExprLoc)
    )

// DW_TAG
enum TagEncoding(val v: Int) extends Uleb128Enum {
    case ArrayType extends TagEncoding(0x01)
    case FormalParameter extends TagEncoding(0x05)
    case Member extends TagEncoding(0x0d)
    case PointerType extends TagEncoding(0x0f)
    case CompileUnit extends TagEncoding(0x11)
    case StructureType extends TagEncoding(0x13)
    case SubrangeType extends TagEncoding(0x21)
    case BaseType extends TagEncoding(0x24)
    case SubProgram extends TagEncoding(0x2e) // functions
    case Variable extends TagEncoding(0x34)
}

// DW_AT
enum Attribute(val v: Int) extends Uleb128Enum {
    case Sibling extends Attribute(0x01)
    case Location extends Attribute(0x02)
    case Name extends Attribute(0x03)
    case ByteSize extends Attribute(0x0b)
    case StmtList extends Attribute(0x10)
    case LowPC extends Attribute(0x11)
    case HighPC extends Attribute(0x12)
    case Language extends Attribute(0x13)
    case CompDir extends Attribute(0x1b)
    case Producer extends Attribute(0x25)
    case UpperBound extends Attribute(0x2f)
    case DataMemberLocation extends Attribute(0x38)
    case DeclColumn extends Attribute(0x39)
    case DeclFile extends Attribute(0x3a)
    case DeclLine extends Attribute(0x3b)
    case Encoding extends Attribute(0x3e)
    case External extends Attribute(0x3f)
    case FrameBase extends Attribute(0x40)
    case Type extends Attribute(0x49)
    // case AllTailCalls extends Attribute(0x7c)
}

// DW_FORM
enum FormEncoding(val v: Int) extends Uleb128Enum {
    case Addr extends FormEncoding(0x01)
    case Data2 extends FormEncoding(0x05)
    case Data4 extends FormEncoding(0x06)
    case Data8 extends FormEncoding(0x07)
    case String extends FormEncoding(0x08)
    case Data1 extends FormEncoding(0x0b)
    case Strp extends FormEncoding(0x0e)
    case Ref4 extends FormEncoding(0x13)
    case SecOffset extends FormEncoding(0x17)
    case ExprLoc extends FormEncoding(0x18)
    case FlagPresent extends FormEncoding(0x19)
    case LineStrp extends FormEncoding(0x1f)
}

enum BaseTypeEncoding(val v: Int) extends ByteEnum {
    case Boolean extends BaseTypeEncoding(0x02)
    case SignedInt extends BaseTypeEncoding(0x05)
    case UnsignedChar extends BaseTypeEncoding(0x08)
}

// DW_OP
enum ExprEncoding(val v: Int) extends ByteEnum {
    case FP extends ExprEncoding(0x91) // DW_OP_fbreg
    case CallFrameCFA extends ExprEncoding(0x9c) // DW_OP_call_frame_cfa
}

enum Language(val v: Int) extends ByteEnum {
    case C11 extends Language(0x001d)
}

enum UnitType(val v: Int) extends DebugEnum {
    case Compile extends UnitType(0x1)
}
