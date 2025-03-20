package wacc.backend.codegen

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
case object ArrayRefLabel extends DebugDataRefLabel("array")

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
private[codegen] trait DebugEnum {
    val v: Int
    def toNum(): Numeric = Numeric(v)
}

implicit def intConversion(n: Int): Numeric = Numeric(n)
implicit def enumConversion(dEnum: DebugEnum): Numeric = dEnum.toNum()

private[codegen] trait Uleb128Enum extends DebugEnum
implicit def uleb128Conversion(dEnum: Uleb128Enum): Dbg_Uleb128 = Dbg_Uleb128(dEnum)

private[codegen] trait ByteEnum extends DebugEnum
implicit def byteConversion(dEnum: ByteEnum): Dbg_Byte = Dbg_Byte(dEnum)

implicit def boolConversion(b: Boolean): Dbg_Byte = if (b) then Dbg_Byte(0x1) else Dbg_Byte(0x0)

case class DebugReg(val id: Int) extends ByteEnum with XReg {

    private val base: Int = 0x50
    val v = base + id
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
