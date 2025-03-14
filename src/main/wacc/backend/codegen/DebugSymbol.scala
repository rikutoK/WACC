package wacc.backend.codegen

import scala.collection.mutable.ListBuffer

sealed abstract class DebugSymbol(mnemonic: String) extends Instruction(s".$mnemonic")

case class Dbg_File(fileIndex: Int, filename: String) extends DebugSymbol("file") {
    override val tabs: Int = 0
    override def repr() = s".file $fileIndex \"$filename\""
}

enum TypeSpecifier(val specifier: String) extends Representable {
    case Function extends TypeSpecifier("%function")

    def repr(): String = specifier
}

case class Dbg_Type(label: Label, typeSpecifier: TypeSpecifier) extends DebugSymbol("type") {
    override val tabs: Int = 0
}

case class Dbg_Size(label: Label) extends DebugSymbol("size") {
    override def repr(): String = s".size ${label.repr()}, .-${label.repr()}"
}

case class Dbg_Location(fileIndex: Int, pos: (Int, Int)) extends DebugSymbol("loc") {
    override def repr(): String = s".loc $fileIndex ${pos._1} ${pos._2}"
}

// Call Frame Information
case object Dbg_CFIStart extends DebugSymbol("cfi_startproc")

case object Dbg_CFIEnd extends DebugSymbol("cfi_endproc")

case class Dbg_CFIOffset(register: Reg, offset: Int) extends DebugSymbol("cfi_offset")

case class Dbg_CFIFrameAddress(register: Reg, offest: Int) extends DebugSymbol("cfi_def_cfa")

case class Dbg_CFIFrameAddressRegister(register: Reg) extends DebugSymbol("cfi_def_cfa_register")

case class Dbg_CFIFrameAddressOffset(offset: Int) extends DebugSymbol("cfi_def_cfa_offset")

case class Dbg_CFIRestore(register: Reg) extends DebugSymbol("cfi_restore")

extension (debugSymbols: ListBuffer[Instruction]) {
    def ?(debugFlag: Boolean = false) =
        if debugFlag then debugSymbols else debugSymbols.filterNot(_.isInstanceOf[DebugSymbol])
}

enum SectionType extends Representable {
    case Debug_Info extends SectionType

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
) extends DebugSymbol("section") {
    override val tabs: Int = 0
}
case object Dbg_Section {
    def apply(sectionType: SectionType, flags: Flags, dataType: DataType, alignmentBytes: Int) =
        new Dbg_Section(sectionType, flags, dataType, Some(alignmentBytes))
    def apply(sectionType: SectionType, flags: Flags, dataType: DataType) =
        new Dbg_Section(sectionType, flags, dataType)
}

// Data
sealed trait DebugData extends Representable

case class Numeric(v: Int) extends DebugData {
    def repr(): String = v.toHexString
}

sealed trait Dbg_Label extends DebugData {
    val name: String
    def repr(): String = name
}

case class Difference(end: Dbg_Label, start: Dbg_Label) extends DebugData {
    def repr(): String = s"${end.repr()}-${start.repr()}"
}
case class Dbg_Byte(val data: DebugData) extends DebugSymbol("byte")
case class Dbg_2Byte(val data: DebugData) extends DebugSymbol("2byte")
case class Dbg_4Byte(val data: DebugData) extends DebugSymbol("4byte")
case class Dbg_8Byte(val data: DebugData) extends DebugSymbol("8byte")
case class Dbg_Sleb128(val data: DebugData) extends DebugSymbol("sleb128")
case class Dbg_Uleb128(val data: DebugData) extends DebugSymbol("uleb128")
case class Dbg_StringData(val v: String) extends DebugSymbol("string")

// Labels
sealed trait DebugSectionType(val name: String) extends Dbg_Label {
    val index: Int

    override def repr(): String = s"L$name$index"
}
case class FunctionBegin(val index: Int) extends DebugSectionType("FB")
case class FunctionEnd(val index: Int) extends DebugSectionType("FE")
case class FileBegin(val index: Int) extends DebugSectionType("text")
case class FileEnd(val index: Int) extends DebugSectionType("etext")

case class Dbg_DefLabel(label: Dbg_Label) extends DebugSymbol(s"${label.repr()}:") {
    override val tabs: Int = 0
    override lazy val args: List[Representable] = List()
}

def generateDebugInfo(): ListBuffer[Instruction] = {
    ListBuffer(
      Dbg_Section(SectionType.Debug_Info, Flags(false, false), ProgramData)
    )
}

def generateDebugAbbrev(): ListBuffer[Instruction] = {
    ListBuffer.empty
}
