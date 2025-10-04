package com.sparse.codegen

import com.slex.parsers.SparseAtom._
import com.slex.parsers.SparseAtom
import com.slex.parsers.SparseParser

object CodeGen {
    def codegen(sparseFile: String): Unit = {
        val ast: SparseAtom.LANG = SparseParser(new File(sparseFile)) match
            case SparseParser.Success(tree, _) => tree
            case SparseParser.Failure(msg, _) => throw new Exception(msg)
            case SparseParser.Error(msg, _) => throw new Exception(msg)

        val name: String = ast.header.name
        val ast_def: List[AST_DEF] = ast.ast_def
    }
}