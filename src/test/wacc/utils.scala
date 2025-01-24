package wacc

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters._
import org.scalatest.Inspectors._

import parsley.{Success, Failure}


def readFile(path: Path): String =
    Files.readString(path)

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

def check_valid_files(directory: String): Unit = {
    val filepaths = listFilePaths(directory)
    forEvery(filepaths) { filepath =>
        val parse_result = is_parse_successful(filepath)
        assert(parse_result, filepath.getFileName.toString())
    }
}

def check_invalid_files(directory: String): Unit = {
    val filepaths = listFilePaths(directory)
    forEvery(filepaths) { filepath =>
        val parse_result = is_parse_successful(filepath)
        assert(!parse_result, filepath.getFileName.toString())
    }
}