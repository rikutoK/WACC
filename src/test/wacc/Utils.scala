package wacc

import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters._
import wacc.syntax.parser

import parsley.{Success, Failure}

def readFile(path: Path): String =
    Files.readString(path)

// Gets the directories within a directory.
def getDirs(directory: String): List[String] = {
    Files
        .list(Paths.get(directory))
        .filter(Files.isDirectory(_))
        .map(_.getFileName.toString)
        .iterator
        .asScala
        .toList
}

// Recursively gets all the files in a directory.
def listFilePaths(directory: String): List[Path] = {
    val path = Paths.get(directory)
    Files.walk(path).iterator().asScala.filter(Files.isRegularFile(_)).toList
}

def is_parse_successful(filepath: Path): Boolean =
    parser.parse(readFile(filepath)) match {
        case Success(_) => true
        case Failure(_) => false
    }
