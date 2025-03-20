package wacc.backend.codegen

import java.nio.file.Paths
import scala.collection.mutable
import scala.collection.mutable.ListBuffer

import wacc.frontend.semantics.{GeneralFun, Fun, ExternalFun}
import wacc.frontend.{semantics}
import java.nio.file.Path

object DebugInfoGenerator {
    val strIndexes = StrIndexes(0)
    val lineStrIndexes = StrIndexes(0)

    // For 32-bit DWARF v5
    def generateDebugInfo(fs: List[GeneralFun], includeMain: Boolean, mainPos: (Int, Int))(using
        funIndexes: StrIndexes,
        varToMem: VarMemMap,
        funMemMap: mutable.Map[GeneralFun, VarMemMap],
        fileCtx: FileCtx
    ): ListBuffer[Instruction] = {

        val file = Paths.get(fileCtx.name)

        val infoHeader: ListBuffer[Instruction] = ListBuffer(
          Dbg_Section(SectionType.Debug_Info, Flags(false, false), ProgramData),
          Dbg_DefLabel(DebugInfo(0)),
          Dbg_4Byte(Difference(DebugInfoEnd, DebugInfoStart)), // Length of the section
          Dbg_DefLabel(DebugInfoStart),
          Dbg_2Byte(0x5), // DWARF version 5
          Dbg_Byte(UnitType.Compile), // Unit Type
          Dbg_Byte(0x8), // Address Size: 8 bytes for a 64 bit system.
          Dbg_4Byte(DebugAbbrev(0)) // Offset to Debug Abbreviation Table
        ) ++ makeCompileUnit("WACC Compiler", Language.C11, file.getFileName(), file.getParent())

        val infoContent: ListBuffer[Instruction] =
            (if (includeMain) then
                 makeFunction("main", mainPos, isMain = true, semantics.IntST, List(), varToMem)
             else ListBuffer.empty)
            // Variable Info
                ++ varToMem.foldLeft(ListBuffer.empty[Instruction])((acc, e) =>
                    val (id, regOrMem) = e
                    val name = id.v.split("-")(0)
                    acc ++ makeVariable(name, id.pos, id.semType, regOrMem)
                )
                // Function Info
                ++ fs.foldLeft(ListBuffer.empty[Instruction])((acc, f) =>
                    val nameStr = f.name.v
                    acc ++ (f match {
                        case fun: Fun =>
                            makeFunction(
                              nameStr,
                              fun.pos,
                              isMain = false,
                              f.retT,
                              f.params,
                              funMemMap(f)
                            )
                        case fun: ExternalFun =>
                            throw new NotImplementedError(
                              "External Functions not yet implemented"
                            )
                    })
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
          Dbg_DefLabel(DebugAbbrev(0))
        ) ++ ListBuffer[Abbreviation](
          CompileUnitAbbrev,
          FunctionAbbrev,
          VariableAbbrev,
          BaseTypeAbbrev,
          ArrayTypeAbbrev,
          SubrangeTypeAbbrev,
          StructureTypeAbbrev,
          MemberAbbrev,
          FormalParameterAbbrev
        ).map(_.symbols).flatten :+ Dbg_Byte(0x0) // termination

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

    private def makeCompileUnit(
        producer: String,
        languageCode: Language,
        fileName: Path,
        compDir: Path
    ): ListBuffer[Instruction] = {
        ListBuffer[Instruction](
          AbbrevCode.CompilationUnit,
          Dbg_4Byte(StringLabel(strIndexes.getIndex(producer))),
          languageCode,
          //   Dbg_4Byte(LineStringLabel(lineStrIndexes.getIndex(file.getFileName().toString()))), // File name
          //   Dbg_4Byte(LineStringLabel(lineStrIndexes.getIndex(file.getParent().toString()))), // Compilation Directory
          Dbg_4Byte(
            Difference(
              LineStringLabel(lineStrIndexes.getIndex(fileName.toString())),
              DebugLineStr(0)
            )
          ), // File name
          Dbg_4Byte(
            Difference(
              LineStringLabel(lineStrIndexes.getIndex(compDir.toString())),
              DebugLineStr(0)
            )
          ), // Compilation Directory
          Dbg_8Byte(FileBegin(0)), // LO_PC
          Dbg_8Byte(Difference(FileEnd(0), FileBegin(0))), // HI_PC
          Dbg_4Byte(DebugLine(0)) // Offset to Debug Line Section
        )
    }
    private def makeFunction(
        name: String,
        pos: (Int, Int),
        isMain: Boolean,
        retT: semantics.SemType,
        params: List[semantics.Parameter],
        varToMem: VarMemMap
    )(using fileCtx: FileCtx, funIndexes: StrIndexes): ListBuffer[Instruction] = {
        val strIndex = if (isMain) then 0 else strIndexes.getIndex(name)
        val funIndex = if (isMain) then 0 else funIndexes.getIndex(name)

        ListBuffer[Instruction](
          AbbrevCode.Function,
          Dbg_4Byte(StringLabel(strIndex)),
          Dbg_Byte(fileCtx.index),
          Dbg_Byte(pos._1),
          Dbg_Byte(pos._2),
          getTypeRef(retT),
          Dbg_8Byte(FunctionBegin(funIndex)),
          Dbg_8Byte(
            Difference(
              FunctionEnd(funIndex),
              FunctionBegin(funIndex)
            )
          ),
          Dbg_Uleb128(0x1),
          ExprEncoding.CallFrameCFA,
          //  getTypeRef(retT),
          Dbg_4Byte(0)
        ) ++ params.foldLeft(ListBuffer.empty)((acc, p) =>
            makeParameter(p.name.v, p.pos, p.paramType, varToMem(p.name))
        )
    }

    private def makeVariable(
        name: String,
        pos: (Int, Int),
        semType: semantics.SemType,
        loc: RegOrMem
    )(using fileCtx: FileCtx): ListBuffer[Instruction] = {
        ListBuffer[Instruction](
          AbbrevCode.Variable,
          Dbg_4Byte(StringLabel(strIndexes.getIndex(name))),
          Dbg_Byte(fileCtx.index), // DeclFile
          Dbg_Byte(pos._1), // DeclLine
          Dbg_Byte(pos._2), // DeclColumn
          getTypeRef(semType)
        ) ++ makeLocation(loc) ++ ListBuffer[Instruction](Dbg_Byte(0x0))
    }

    private def makeLocation(loc: RegOrMem): ListBuffer[Instruction] = loc match {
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
    }

    private def makeParameter(
        name: String,
        pos: (Int, Int),
        semType: semantics.SemType,
        loc: RegOrMem
    )(using fileCtx: FileCtx): ListBuffer[Instruction] = {
        ListBuffer[Instruction](
          AbbrevCode.FormalParamter,
          Dbg_4Byte(StringLabel(strIndexes.getIndex(name))),
          Dbg_Byte(fileCtx.index), // DeclFile
          Dbg_Byte(pos._1), // DeclLine
          Dbg_Byte(pos._2), // DeclColumn
          getTypeRef(semType)
        ) ++ makeLocation(loc) ++ ListBuffer[Instruction](Dbg_Byte(0x0))
    }

    private def makeArray(elemType: semantics.SemType, numElems: Int): ListBuffer[Instruction] = {
        ListBuffer[Instruction](
          AbbrevCode.ArrayType,
          getTypeRef(elemType),
          AbbrevCode.SubrangeType,
          getTypeRef(elemType),
          Dbg_Byte(numElems - 1),
          Dbg_Byte(0x0)
        )
    }

    private def makeStructure(
        name: String,
        size: Int,
        pos: (Int, Int),
        members: (String, (Int, Int), semantics.SemType, Int)*
    )(using fileCtx: FileCtx) = {
        ListBuffer[Instruction](
          AbbrevCode.StructureType,
          Dbg_4Byte(StringLabel(strIndexes.getIndex(name))),
          Dbg_Byte(size),
          Dbg_Byte(fileCtx.index), // DeclFile
          Dbg_Byte(pos._1), // DeclLine
          Dbg_Byte(pos._2) // DeclColumn
        ) ++ members.foldLeft(ListBuffer.empty)((acc, m) =>
            acc ++ makeMember(m._1, m._2, m._3, m._4)
        ) ++ ListBuffer[Instruction](Dbg_Byte(0x0))
    }

    private def makeMember(name: String, pos: (Int, Int), semType: semantics.SemType, offset: Int)(
        using fileCtx: FileCtx
    ): ListBuffer[Instruction] = {
        ListBuffer[Instruction](
          AbbrevCode.Member,
          Dbg_4Byte(StringLabel(strIndexes.getIndex(name))),
          Dbg_Byte(fileCtx.index), // DeclFile
          Dbg_Byte(pos._1), // DeclLine
          Dbg_Byte(pos._2), // DeclColumn
          getTypeRef(semType),
          Dbg_Byte(offset),
          Dbg_Byte(0x0)
        )
    }
}
