(***********************************************************************)
(*                                                                     *)
(*                                OCaml                                *)
(*                                                                     *)
(*            Xavier Leroy, projet Cristal, INRIA Rocquencourt         *)
(*                                                                     *)
(*  Copyright 1996 Institut National de Recherche en Informatique et   *)
(*  en Automatique.  All rights reserved.  This file is distributed    *)
(*  under the terms of the Q Public License version 1.0.               *)
(*                                                                     *)
(***********************************************************************)

(* The lexer definition *)

{
open Std
open Lexing
open Parser_raw

(* Update the current location with file name and line number. *)

let update_loc lexbuf file line absolute chars =
  let pos = lexbuf.lex_curr_p in
  let new_file = match file with
                 | None -> pos.pos_fname
                 | Some s -> s
  in
  lexbuf.lex_curr_p <- { pos with
    pos_fname = new_file;
    pos_lnum = if absolute then line else pos.pos_lnum + line;
    pos_bol = pos.pos_cnum - chars;
  }

let validate_ext raw_name =
  match Misc.Utf8_lexeme.normalize raw_name with
  | Error _ -> None
  | Ok name ->
    match Misc.Utf8_lexeme.validate_identifier name with
    | Misc.Utf8_lexeme.Valid -> Some name
    | Misc.Utf8_lexeme.Invalid_character _
    | Misc.Utf8_lexeme.Invalid_beginning _ -> None

let ident_ext raw_name =
  match validate_ext raw_name with
  | None -> EOL
  | Some name ->
    if Misc.Utf8_lexeme.is_capitalized name then UIDENT name
    else LIDENT name

let label_ext raw_name =
  match validate_ext raw_name with
  | Some name when not (Misc.Utf8_lexeme.is_capitalized name) -> Some name
  | Some _ | None -> None
}

let newline = ('\013'* '\010')
let blank = [' ' '\009' '\012']
let lowercase = ['a'-'z' '_']
let uppercase = ['A'-'Z']
let identchar = ['A'-'Z' 'a'-'z' '_' '\'' '0'-'9']
let utf8 = ['\192'-'\255'] ['\128'-'\191']*
let identstart_ext = lowercase | uppercase | utf8
let identchar_ext = identchar | utf8
let ident_ext = identstart_ext identchar_ext*
let symbolchar =
  ['!' '$' '%' '&' '*' '+' '-' '.' '/' ':' '<' '=' '>' '?' '@' '^' '|' '~']
let symbolcharnopercent =
  ['!' '$' '&' '*' '+' '-' '.' '/' ':' '<' '=' '>' '?' '@' '^' '|' '~']
let decimal_literal =
  ['0'-'9'] ['0'-'9' '_']*
let hex_literal =
  '0' ['x' 'X'] ['0'-'9' 'A'-'F' 'a'-'f']['0'-'9' 'A'-'F' 'a'-'f' '_']*
let oct_literal =
  '0' ['o' 'O'] ['0'-'7'] ['0'-'7' '_']*
let bin_literal =
  '0' ['b' 'B'] ['0'-'1'] ['0'-'1' '_']*
let int_literal =
  decimal_literal | hex_literal | oct_literal | bin_literal
let float_literal =
  ['0'-'9'] ['0'-'9' '_']*
  ('.' ['0'-'9' '_']* )?
  (['e' 'E'] ['+' '-']? ['0'-'9'] ['0'-'9' '_']*)?
let dotsymbolchar =
  ['!' '$' '%' '&' '*' '+' '-' '/' ':' '=' '>' '?' '@' '^' '|']
let kwdopchar =
  ['$' '&' '*' '+' '-' '/' '<' '=' '>' '@' '^' '|']

rule token = parse
  | "_" { EOL }
  | newline
      { update_loc lexbuf None 1 false 0;
        token lexbuf }
  | blank +
      { token lexbuf }
  | "~" (lowercase identchar *) as label ':'
      { LABEL label }
  | "~" (ident_ext as raw_name) ':'
      { match label_ext raw_name with
        | Some label -> LABEL label
        | None -> EOL }
  | "?"
      { QUESTION }
  | "?" (lowercase identchar *) as label ':'
      { OPTLABEL label }
  | "?" (ident_ext as raw_name) ':'
      { match label_ext raw_name with
        | Some label -> OPTLABEL label
        | None -> EOL }
  | ("let" kwdopchar dotsymbolchar *) as op { LETOP op }
  | ("and" kwdopchar dotsymbolchar *) as op { ANDOP op }
  | (lowercase identchar *) as ident
    { LIDENT ident }
  | (uppercase identchar *) as ident
    { UIDENT ident }
  | ident_ext as raw_name
    { ident_ext raw_name }
  | "`"  { BACKQUOTE }
  | "'"  { QUOTE }
  | "("  { LPAREN }
  | ")"  { RPAREN }
  | "."  { DOT }
  | "!" symbolchar +
            { PREFIXOP(Lexing.lexeme lexbuf) }
  | ['~' '?'] symbolchar +
            { PREFIXOP(Lexing.lexeme lexbuf) }
  | ['=' '<' '|' '&' '$' '>'] symbolchar *
            { INFIXOP0(Lexing.lexeme lexbuf) }
  | ['@' '^'] symbolchar *
            { INFIXOP1(Lexing.lexeme lexbuf) }
  | ['+' '-'] symbolchar *
            { INFIXOP2(Lexing.lexeme lexbuf) }
  | "**" symbolchar *
            { INFIXOP4(Lexing.lexeme lexbuf) }
  | '%'     { PERCENT }
  | ['*' '/' '%'] symbolchar *
            { INFIXOP3(Lexing.lexeme lexbuf) }
  | '#' (symbolchar | '#') +
            { let s = Lexing.lexeme lexbuf in
              HASHOP s }
  | eof { EOF }
  | "'" newline "'"
      { update_loc lexbuf None 1 false 1;
        EOL }
  | "'\\" newline
      { update_loc lexbuf None 1 false 0;
        EOL }
  | int_literal
  | float_literal
  | int_literal "l"
  | int_literal "L"
  | int_literal "n"
  | ".<"
  | ">."
  | ".~"
  | "~"
  | "\""
  | "{" lowercase* "|"
  | "'" [^ '\\' '\'' '\010' '\013'] "'"
  | "'\\" ['\\' '\'' '"' 'n' 't' 'b' 'r' ' '] "'"
  | "'\\" ['0'-'9'] ['0'-'9'] ['0'-'9'] "'"
  | "'\\" 'x' ['0'-'9' 'a'-'f' 'A'-'F'] ['0'-'9' 'a'-'f' 'A'-'F'] "'"
  | "'\\" _
  | "(*"
  | "(*)"
  | "*)"
  | "#"
  | "&"
  | "&&"
  | "*"
  | ","
  | "->"
  | ".."
  | ":"
  | "::"
  | ":="
  | ":>"
  | ";"
  | ";;"
  | "<"
  | "<-"
  | "="
  | "["
  | "[|"
  | "[<"
  | "[>"
  | "]"
  | "{"
  | "{<"
  | "|"
  | "||"
  | "|]"
  | ">"
  | ">]"
  | "}"
  | ">}"
  | "[@"
  | "[%"
  | "[%%"
  | "[@@"
  | "[@@@"
  | "!"

  | "!="
  | "+"
  | "+."
  | "+="
  | "-"
  | "-."
    { EOL }
  | _ { EOL }

