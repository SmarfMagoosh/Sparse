package com.sparse.parsers

import java.io.File
import java.util.Scanner
import scala.util.matching.Regex
import scala.util.parsing.combinator.RegexParsers

object SparseParser extends RegexParsers {
    val lower: Regex = "[a-z][a-z_]*".r
    val upper: Regex = "[A-Z][A-Z_]*".r
    val name: Regex = "[A-Z][a-z]*".r
    val any: Regex = "[A-Za-z0-9_]+".r

    def apply(s: String): ParseResult[SparseAtom.LANG] = parseAll(lang, s)

    def apply(f: File): ParseResult[SparseAtom.LANG] = {
        val scantron = new Scanner(f)
        val sb = new StringBuilder()
        while scantron.hasNextLine do {
            sb.append(scantron.nextLine())
            sb.append("\n")
        }
        parseAll(lang, sb.toString())
    }

    def lang: Parser[SparseAtom.LANG] =
        header ~ ast_defs ~ rules ^^ { case h ~ a ~ r => SparseAtom.LANG.apply(h, a, r) }

    def header: Parser[SparseAtom.HEADER] =
        ("%%" ~> "%language" ~> name) ~
        ("%start" ~> nonterm <~ "%%") ^^ { case n ~ s => SparseAtom.HEADER.apply(n, s) }

    def nonterm: Parser[SparseAtom.NONTERM] =
        lower ^^ SparseAtom.NONTERM.apply

    def ast_defs: Parser[List[SparseAtom.AST_DEF]] =
        "%ast" ~> ":" ~> rep1sep(ast_def, "|") ^^ identity

    def ast_def: Parser[SparseAtom.AST_DEF] =
        (name <~ "(") ~
        (repsep(field, ",") <~ ")") ^^ { case n ~ fs => SparseAtom.AST_DEF.apply(n, fs) }

    def field: Parser[SparseAtom.FIELD] =
        (lower <~ ":") ~ fieldType ^^ { case n ~ t => SparseAtom.FIELD.apply(n, t) }

    def fieldType: Parser[String] =
        (any <~ "[") ~ rep1sep(fieldType, ",") <~ "]" ^^ { case fst ~ snd => s"$fst[${snd.mkString(",")}]"}
        | "(" ~> rep1sep(fieldType, ",") <~ ")" ^^ { _.mkString("(", ", ", ")")}
        | any ^^ identity

    def rules: Parser[List[SparseAtom.RULE]] =
        "%grammar" ~> rep(rule) ^^ identity
    
    def rule: Parser[SparseAtom.RULE] =
        (nonterm <~ ":") ~
        rep1sep(production, "|") <~ ";" ^^ { case t ~ ps => SparseAtom.RULE.apply(t, ps) }
    
    def production: Parser[SparseAtom.PRODUCTION] =
        rep1(termOrNonterm) ~ action ^^ { case p ~ a => SparseAtom.PRODUCTION.apply(p, a)}
        
    def termOrNonterm: Parser[Either[SparseAtom.NONTERM, SparseAtom.TERM]] =
        term ^^ { Right.apply }
        | nonterm ^^ { Left.apply }

    def term: Parser[SparseAtom.TERM] = upper ^^ SparseAtom.TERM.apply

    def action: Parser[String] = "{" ~> "[^}]*".r <~ "}" ^^ identity
}