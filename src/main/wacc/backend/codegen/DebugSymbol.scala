package wacc.backend.codegen

import java.nio.file.Paths
import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import scala.language.implicitConversions

import wacc.frontend.semantics.{GeneralFun, Fun, ExternalFun}
import wacc.frontend.{semantics}

sealed abstract class DebugSymbol(mnemonic: String) extends Instruction(mnemonic)

case class Dbg_File(fileIndex: Int, filename: String) extends DebugSymbol("file") {
    override val tabs: Int = 0
    override def repr() = s".file $fileIndex \"$filename\""
}

enum TypeSpecifier(val specifier: String) extends Representable {
    case Function extends TypeSpecifier("%function")

    def repr(): String = specifier
}

case class Dbg_Type(label: Label, typeSpecifier: TypeSpecifier) extends DebugSymbol(".type") {
    override val tabs: Int = 0
}

case class Dbg_Size(label: Label) extends DebugSymbol(".size") {
    override def repr(): String = s".size ${label.repr()}, .-${label.repr()}"
}

case class Dbg_Location(fileIndex: Int, pos: (Int, Int)) extends DebugSymbol("loc") {
    override def repr(): String = s".loc $fileIndex ${pos._1} ${pos._2}"
}

// Call Frame Information
case object Dbg_CFIStart extends DebugSymbol(".cfi_startproc")

case object Dbg_CFIEnd extends DebugSymbol(".cfi_endproc")

case class Dbg_CFIOffset(register: Reg, offset: Int) extends DebugSymbol(".cfi_offset")

case class Dbg_CFIFrameAddress(register: Reg, offest: Int) extends DebugSymbol(".cfi_def_cfa")

case class Dbg_CFIFrameAddressRegister(register: Reg) extends DebugSymbol(".cfi_def_cfa_register")

case class Dbg_CFIFrameAddressOffset(offset: Int) extends DebugSymbol(".cfi_def_cfa_offset")

case class Dbg_CFIRestore(register: Reg) extends DebugSymbol(".cfi_restore")

extension (debugSymbols: ListBuffer[Instruction]) {
    def ?(using debugFlag: Boolean) =
        if debugFlag then debugSymbols else debugSymbols.filterNot(_.isInstanceOf[DebugSymbol])
}

enum SectionType extends Representable {
    case Debug_Info extends SectionType
    case Debug_Abbrev extends SectionType
    case Debug_Aranges extends SectionType
    case Debug_Line extends SectionType
    case Debug_Str extends SectionType
    case Debug_Line_Str extends SectionType

    def repr(): String = s".${this.toString().toLowerCase()}"
}

case class Flags(mergeable: Boolean, stringFormat: Boolean) extends Representable {
    def repr(): String = s"\"${if mergeable then "M" else ""}${if stringFormat then "S" else ""}\""
}
sealed trait DataType extends Representable

case object ProgramData extends DataType {
    def repr(): String = "@progbits"
}

case class Dbg_Section(
    sectionType: SectionType,
    flags: Flags,
    dataType: DataType,
    alignmentBytes: Option[Int] = None
) extends DebugSymbol(".section") {
    override val tabs: Int = 0
}
case object Dbg_Section {
    def apply(sectionType: SectionType, flags: Flags, dataType: DataType, alignmentBytes: Int) =
        new Dbg_Section(sectionType, flags, dataType, Some(alignmentBytes))
    def apply(sectionType: SectionType, flags: Flags, dataType: DataType) =
        new Dbg_Section(sectionType, flags, dataType)
}

// Labels
sealed trait Dbg_Label extends DebugData {
    val name: String
    def repr(): String = name
}

sealed trait DebugLabelType(val name: String) extends Dbg_Label {
    val index: Int

    override def repr(): String = s".L$name$index"
}
case class FunctionBegin(val index: Int) extends DebugLabelType("FB")
case class FunctionEnd(val index: Int) extends DebugLabelType("FE")
case class FileBegin(val index: Int) extends DebugLabelType("text")
case class FileEnd(val index: Int) extends DebugLabelType("etext")
case class DebugInfo(val index: Int) extends DebugLabelType("debug_info")

case class DebugStr(val index: Int) extends DebugLabelType("debug_str")
case class DebugLine(val index: Int) extends DebugLabelType("debug_line")
case class DebugLineStr(val index: Int) extends DebugLabelType("debug_line_str")

case object DebugInfoStart extends DebugLabelType("debug_info_start") { val index: Int = 0 }
case object DebugInfoEnd extends DebugLabelType("debug_info_end") { val index: Int = 0 }
case class DebugAbbrev(val index: Int) extends DebugLabelType("debug_abbrev")

case class Dbg_DefLabel(label: Dbg_Label) extends DebugSymbol(s"${label.repr()}:") {
    override val tabs: Int = 0
    override lazy val args: List[Representable] = List()
}

case class StringLabel(val index: Int) extends DebugLabelType("ASF")
case class LineStringLabel(val index: Int) extends DebugLabelType("LASF")

sealed trait DebugDataRefLabel(val name: String) extends Dbg_Label {
    override def repr(): String = s".L$name"
}
case object IntRefLabel extends DebugDataRefLabel("int")
case object CharRefLabel extends DebugDataRefLabel("char")
case object BoolRefLabel extends DebugDataRefLabel("bool")

// Data
sealed trait DebugData extends Representable

case class Numeric(v: Int) extends DebugData {
    def repr(): String = if (v > 0) then s"0x${v.toHexString}" else v.toString
}

case class Difference(end: Dbg_Label, start: Dbg_Label) extends DebugData {
    def repr(): String = s"${end.repr()} - ${start.repr()}"
}
case class Dbg_Byte(val data: DebugData) extends DebugSymbol(".byte")
case class Dbg_2Byte(val data: DebugData) extends DebugSymbol(".2byte")
case class Dbg_4Byte(val data: DebugData) extends DebugSymbol(".4byte")
case class Dbg_8Byte(val data: DebugData) extends DebugSymbol(".8byte")
case class Dbg_Sleb128(val data: DebugData) extends DebugSymbol(".sleb128")
case class Dbg_Uleb128(val data: DebugData) extends DebugSymbol(".uleb128")
case class Dbg_StringData(val v: String) extends DebugSymbol(".string")

// Debug Enums
sealed trait DebugEnum {
    val v: Int
    def toNum(): Numeric = Numeric(v)
}

implicit def intConversion(n: Int): Numeric = Numeric(n)
implicit def enumConversion(dEnum: DebugEnum): Numeric = dEnum.toNum()

sealed trait Uleb128Enum extends DebugEnum
implicit def uleb128Conversion(dEnum: Uleb128Enum): Dbg_Uleb128 = Dbg_Uleb128(dEnum)

sealed trait ByteEnum extends DebugEnum
implicit def byteConversion(dEnum: ByteEnum): Dbg_Byte = Dbg_Byte(dEnum)
enum UnitType(val v: Int) extends DebugEnum {
    case Compile extends UnitType(0x1)
}

val DW_CHILDREN_no = Dbg_Byte(0x0)
val DW_CHILDREN_yes = Dbg_Byte(0x1)

// DW_TAG
enum TagEncoding(val v: Int) extends Uleb128Enum {
    case CompileUnit extends TagEncoding(0x11)
    case BaseType extends TagEncoding(0x24)
    case SubProgram extends TagEncoding(0x2e) // functions
    case Variable extends TagEncoding(0x34)
}

// DW_AT
enum Attribute(val v: Int) extends Uleb128Enum {
    case Location extends Attribute(0x02)
    case Name extends Attribute(0x03)
    case ByteSize extends Attribute(0x0b)
    case StmtList extends Attribute(0x10)
    case LowPC extends Attribute(0x11)
    case HighPC extends Attribute(0x12)
    case Language extends Attribute(0x13)
    case CompDir extends Attribute(0x1b)
    case Producer extends Attribute(0x25)
    case DeclColumn extends Attribute(0x39)
    case DeclFile extends Attribute(0x3a)
    case DeclLine extends Attribute(0x3b)
    case Encoding extends Attribute(0x3e)
    case External extends Attribute(0x3f)
    case FrameBase extends Attribute(0x40)
    case Type extends Attribute(0x49)
    // case Sibling extends Attribute(0x7c)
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

case class DebugReg(val id: Int) extends ByteEnum with XReg {

    private val base: Int = 0x50
    val v = base + id
}

enum AbbrevCode(val v: Int) extends Uleb128Enum {
    case CompilationUnit extends AbbrevCode(0x1)
    case Function extends AbbrevCode(0x2)
    case ExternalFunction extends AbbrevCode(0x3)
    case Variable extends AbbrevCode(0x4)
    case BaseType extends AbbrevCode(0x5)
}

def getTypeRef(t: semantics.SemType): DebugSymbol = {
    t match {
        case semantics.IntST =>
            Dbg_4Byte(IntRefLabel)
        case semantics.CharST =>
            Dbg_4Byte(CharRefLabel)
        case semantics.BoolST =>
            Dbg_4Byte(BoolRefLabel)
        case semantics.StringST =>
            throw new NotImplementedError("Not Implemented Yet")
            Dbg_4Byte(0x5e)
    }
}

// For 32-bit DWARF v5
def generateDebugInfo(fs: List[GeneralFun], includeMain: Boolean, mainPos: (Int, Int))(using
    funIndexes: StrIndexes,
    varToMem: VarMemMap,
    fileCtx: FileCtx
): ListBuffer[Instruction] = {
    val strIndexes = StrIndexes(0)
    val lineStrIndexes = StrIndexes(0)

    val file = Paths.get(fileCtx.name)

    val infoHeader: ListBuffer[Instruction] = ListBuffer(
      Dbg_Section(SectionType.Debug_Info, Flags(false, false), ProgramData),
      Dbg_DefLabel(DebugInfo(0)),
      Dbg_4Byte(Difference(DebugInfoEnd, DebugInfoStart)), // Length of the section
      Dbg_DefLabel(DebugInfoStart),
      Dbg_2Byte(0x5), // DWARF version 5
      Dbg_Byte(UnitType.Compile), // Unit Type
      Dbg_Byte(0x8), // Address Size: 8 bytes for a 64 bit system.
      Dbg_4Byte(DebugAbbrev(0)), // Offset to Debug Abbreviation Table

      AbbrevCode.CompilationUnit,
      Dbg_4Byte(StringLabel(strIndexes.getIndex("WACC Compiler"))),
      Dbg_Byte(0x001d), // For custom Language TODO
      //   Dbg_4Byte(LineStringLabel(lineStrIndexes.getIndex(file.getFileName().toString()))), // File name
      //   Dbg_4Byte(LineStringLabel(lineStrIndexes.getIndex(file.getParent().toString()))), // Compilation Directory
      Dbg_4Byte(
        Difference(
          LineStringLabel(lineStrIndexes.getIndex(file.getFileName().toString())),
          DebugLineStr(0)
        )
      ), // File name
      Dbg_4Byte(
        Difference(
          LineStringLabel(lineStrIndexes.getIndex(file.getParent().toString())),
          DebugLineStr(0)
        )
      ), // Compilation Directory
      Dbg_8Byte(FileBegin(0)), // LO_PC
      Dbg_8Byte(Difference(FileEnd(0), FileBegin(0))), // HI_PC
      Dbg_4Byte(DebugLine(0)) // Offset to Debug Line Section
    )

    val infoContent: ListBuffer[Instruction] =
        (if (includeMain) then
             val nameStr = "main"
             ListBuffer[Instruction](
               AbbrevCode.Function,
               Dbg_4Byte(StringLabel(strIndexes.getIndex(nameStr))),
               Dbg_Byte(fileCtx.index),
               Dbg_Byte(mainPos._1),
               Dbg_Byte(mainPos._2),
               getTypeRef(semantics.IntST),
               Dbg_8Byte(FunctionBegin(0)),
               Dbg_8Byte(
                 Difference(
                   FunctionEnd(0),
                   FunctionBegin(0)
                 )
               ),
               Dbg_Uleb128(0x1),
               ExprEncoding.CallFrameCFA
             )
         else ListBuffer.empty)
        ++ (
          // Function Info
          fs.foldLeft(ListBuffer.empty[Instruction])((acc, f) =>
              val nameStr = f.name.v
              acc ++ (f match {
                  case fun: Fun =>
                      ListBuffer(
                        AbbrevCode.Function,
                        Dbg_4Byte(StringLabel(strIndexes.getIndex(nameStr))),
                        Dbg_Byte(fileCtx.index),
                        Dbg_Byte(fun.pos._1),
                        Dbg_Byte(fun.pos._2),
                        getTypeRef(f.retT),
                        Dbg_8Byte(FunctionBegin(funIndexes.getIndex(nameStr))),
                        Dbg_8Byte(
                          Difference(
                            FunctionEnd(funIndexes.getIndex(nameStr)),
                            FunctionBegin(funIndexes.getIndex(nameStr))
                          )
                        ),
                        Dbg_Uleb128(0x1),
                        ExprEncoding.CallFrameCFA
                      )
                  case fun: ExternalFun =>
                      throw new NotImplementedError("External Functions not yet implemented")
                      ListBuffer(
                        AbbrevCode.ExternalFunction,
                        Dbg_4Byte(StringLabel(strIndexes.getIndex(nameStr))),
                        //   Dbg_Byte(fileCtx.index),
                        //   Dbg_Byte(fun.pos._1),
                        //   Dbg_Byte(fun.pos._2),
                        Dbg_8Byte(FunctionBegin(funIndexes.getIndex(nameStr))),
                        Dbg_8Byte(
                          Difference(
                            FunctionEnd(funIndexes.getIndex(nameStr)),
                            FunctionBegin(funIndexes.getIndex(nameStr))
                          )
                        )
                      )
              })
          )
        ) ++ varToMem.foldLeft(ListBuffer.empty[Instruction])((acc, e) =>
            val (id, regOrMem) = e
            acc ++ ListBuffer[Instruction](
              AbbrevCode.Variable,
              Dbg_4Byte(StringLabel(strIndexes.getIndex(id.v))), // Name
              Dbg_Byte(fileCtx.index), // DeclFile
              Dbg_Byte(id.pos._1), // DeclLine
              Dbg_Byte(id.pos._2), // DeclColumn
              getTypeRef(id.semType)
            ) ++ (regOrMem match {

                case Mem(reg, Some(Imm(offset))) =>
                    reg match {
                        case FP =>
                            ListBuffer[Instruction](
                              Dbg_Uleb128(0x2),
                              ExprEncoding.FP,
                              Dbg_Sleb128(offset)
                            )
                        case r: Reg =>
                            ListBuffer[Instruction](
                              Dbg_Uleb128(0x2),
                              r.toDbg,
                              Dbg_Sleb128(offset)
                            )

                    }
                case r: Reg =>
                    ListBuffer[Instruction](
                      Dbg_Uleb128(0x1),
                      r.toDbg
                    )
            }) ++ ListBuffer[Instruction](Dbg_Byte(0x0))
        ) ++ ListBuffer[Instruction](
          // ################### Int Definition ###################
          Dbg_DefLabel(IntRefLabel),
          AbbrevCode.BaseType,
          Dbg_Byte(0x4), // int size = 4
          BaseTypeEncoding.SignedInt,
          Dbg_4Byte(StringLabel(strIndexes.getIndex("int"))),
          // ################### Char Definition ###################
          Dbg_DefLabel(CharRefLabel),
          AbbrevCode.BaseType,
          Dbg_Byte(0x1), // char size = 1
          BaseTypeEncoding.UnsignedChar,
          Dbg_4Byte(StringLabel(strIndexes.getIndex("char"))),
          // ################### Bool Definition ###################
          Dbg_DefLabel(BoolRefLabel),
          AbbrevCode.BaseType,
          Dbg_Byte(0x1), // bool size = 1
          BaseTypeEncoding.Boolean,
          Dbg_4Byte(StringLabel(strIndexes.getIndex("bool")))
        )

    val infoFooter: ListBuffer[Instruction] = ListBuffer(Dbg_DefLabel(DebugInfoEnd))

    val debugAbbrev: ListBuffer[Instruction] = ListBuffer(
      Dbg_Section(SectionType.Debug_Abbrev, Flags(false, false), ProgramData),
      Dbg_DefLabel(DebugAbbrev(0)),
      // ########### Compilation Unit Abbreviation ###########
      AbbrevCode.CompilationUnit,
      TagEncoding.CompileUnit,
      DW_CHILDREN_yes,
      Attribute.Producer,
      FormEncoding.Strp,
      Attribute.Language,
      FormEncoding.Data1,
      Attribute.Name,
      FormEncoding.LineStrp,
      Attribute.CompDir,
      FormEncoding.LineStrp,
      Attribute.LowPC,
      FormEncoding.Addr,
      Attribute.HighPC,
      FormEncoding.Data8,
      Attribute.StmtList,
      FormEncoding.SecOffset,
      Dbg_Byte(0x0),
      Dbg_Byte(0x0),
      // ############### Function Abbreviation ##############
      Dbg_Uleb128(AbbrevCode.Function),
      Dbg_Uleb128(TagEncoding.SubProgram),
      DW_CHILDREN_no,
      //   DW_CHILDREN_yes,
      //   Attribute.External,
      //   FormEncoding.FlagPresent,
      Attribute.Name,
      FormEncoding.Strp,
      Attribute.DeclFile,
      FormEncoding.Data1,
      Attribute.DeclLine,
      FormEncoding.Data1,
      Attribute.DeclColumn,
      FormEncoding.Data1,
      Attribute.Type,
      FormEncoding.Ref4,
      Attribute.LowPC,
      FormEncoding.Addr,
      Attribute.HighPC,
      FormEncoding.Data8,
      Attribute.FrameBase,
      FormEncoding.ExprLoc,
      // Attribute Call All Tail Calls
      // Attribute.Sibling,
      // FormEncoding.Ref4,
      Dbg_Byte(0x0),
      Dbg_Byte(0x0),
      // External Function Abbreviation
      // ############### Variable Abbreviation ##############
      AbbrevCode.Variable,
      TagEncoding.Variable,
      DW_CHILDREN_no,
      Attribute.Name,
      FormEncoding.Strp,
      Attribute.DeclFile,
      FormEncoding.Data1,
      Attribute.DeclLine,
      FormEncoding.Data1,
      Attribute.DeclColumn,
      FormEncoding.Data1,
      Attribute.Type,
      FormEncoding.Ref4,
      Attribute.Location,
      FormEncoding.ExprLoc,
      Dbg_Byte(0x0),
      Dbg_Byte(0x0),
      // ############### BaseType Abbreviation ###############
      AbbrevCode.BaseType,
      TagEncoding.BaseType,
      DW_CHILDREN_no,
      Attribute.ByteSize,
      FormEncoding.Data1,
      Attribute.Encoding,
      FormEncoding.Data1,
      Attribute.Name,
      FormEncoding.Strp,
      Dbg_Byte(0x0),
      Dbg_Byte(0x0),
      // ################### Termination ###################
      Dbg_Byte(0x0)
    )

    val debugRanges: ListBuffer[Instruction] = ListBuffer(
      Dbg_Section(SectionType.Debug_Aranges, Flags(false, false), ProgramData),
      Dbg_4Byte(0x2c), // Length is 44 bytes
      Dbg_2Byte(0x2), // Version
      Dbg_4Byte(DebugInfo(0)), // Offset into .debug_info
      Dbg_Byte(0x8), // Pointer size
      Dbg_Byte(0x0), // Segment size
      Dbg_2Byte(0x0), // Reserved
      Dbg_2Byte(0x0), // Reserved
      Dbg_8Byte(FileBegin(0)),
      Dbg_8Byte(Difference(FileEnd(0), FileBegin(0))),
      Dbg_8Byte(0x0),
      Dbg_8Byte(0x0)
    )

    val debugLines: ListBuffer[Instruction] = ListBuffer(
      Dbg_Section(SectionType.Debug_Line, Flags(false, false), ProgramData),
      Dbg_DefLabel(DebugLine(0))
    )

    val strInfo: ListBuffer[Instruction] = ListBuffer(
      Dbg_Section(SectionType.Debug_Str, Flags(true, true), ProgramData, 1),
      Dbg_DefLabel(DebugStr(0))
    ) ++ strIndexes.map.foldLeft(ListBuffer.empty)((acc, e) =>
        acc ++ ListBuffer(
          Dbg_DefLabel(StringLabel(e._2)),
          Dbg_StringData(e._1)
        )
    )

    val lineStrInfo: ListBuffer[Instruction] = ListBuffer(
      Dbg_Section(SectionType.Debug_Line_Str, Flags(true, true), ProgramData, 1),
      Dbg_DefLabel(DebugLineStr(0))
    ) ++ lineStrIndexes.map.foldLeft(ListBuffer.empty)((acc, e) =>
        acc ++ ListBuffer(
          Dbg_DefLabel(LineStringLabel(e._2)),
          Dbg_StringData(e._1)
        )
    )

    infoHeader ++ infoContent ++ infoFooter ++ debugAbbrev ++ debugRanges ++ debugLines ++ strInfo ++ lineStrInfo
}
