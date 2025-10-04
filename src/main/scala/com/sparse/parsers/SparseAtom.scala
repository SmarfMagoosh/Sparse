package com.sparse.parsers

enum SparseAtom:
  case LANG(
    header: SparseAtom.HEADER,
    ast_def: List[SparseAtom.AST_DEF],
    rules: List[SparseAtom.RULE]
  )

  // Header Stuff
  case HEADER(
    name: String,
    start: SparseAtom.NONTERM,
  )
  case NONTERM(text: String)

  // Ast definition stuff TODO: see if this can be inferred
  case AST_DEF(
    name: String,
    fields: List[SparseAtom.FIELD]
  )

  case FIELD(name: String, ty: String)

  case RULE(
    name: SparseAtom.NONTERM,
    prods: List[SparseAtom.PRODUCTION]
  )

  case PRODUCTION(
    prods: List[Either[SparseAtom.NONTERM, SparseAtom.TERM]],
    action: String
  )

  case TERM(text: String)

  override def toString: String = this match
    case LANG(header, ast_def, rules) => 
      s"${header.toString}\n\nAst:\n\t${ast_def.map(_.toString).mkString("\n\t")}\n\nGrammar:\n${rules.map(_.toString).mkString("\n\n")}\n"

    case HEADER(name, start) => s"Name: ${name}\nRoot: ${start.toString}"

    case NONTERM(text) => text

    case AST_DEF(name, fields) => s"$name(${fields.map(_.toString).mkString(", ")})"

    case FIELD(name, ty) => s"${name}: ${ty}"

    case RULE(name, prods) => s"${name}\n\t:${prods.map(_.toString).mkString("\n\t| ")}"

    case PRODUCTION(prods, action) => s"${prods.map({ 
      case Left(value) => value.toString
      case Right(value) => value.toString
     }).mkString(" ")} { ${action} }"

    case TERM(text) => text
  
end SparseAtom