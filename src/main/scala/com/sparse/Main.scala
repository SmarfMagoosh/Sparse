package com.sparse

import com.sparse.parsers.SparseAtom
import com.sparse.parsers.SparseParser
import scala.util.parsing.combinator.RegexParsers
import java.io.File
import scala.util.parsing.input.Reader

object Main {
    def toStr(seq: Reader[Char]): String = {
        if seq.atEnd then "" else seq.first + toStr(seq.rest)
    }

    def main(args: Array[String]): Unit = {
        val result = SparseParser(new File("test.sparse")) match
            case SparseParser.Success(tree, rem) => tree
            case SparseParser.Failure(msg, rem) => throw new Exception(s"$msg: ${toStr(rem)}")
            case SparseParser.Error(msg, rem) => throw new Exception(s"$msg: ${toStr(rem)}")
        println(result)
    }
}