{
open Printf
open Lexing
open Parser

exception LexingError of Position.position * string
let error_at pos s = raise (LexingError (pos, s))
let error lexbuf s = error_at (Position.get_pos lexbuf) s

let newline lb p = new_line lb; p lb

let tokens = Hashtbl.create 128
let aliases = Hashtbl.create 128

let prologue = ref true
}

let blank = [' ' '\t' '\012']+
let newline = '\r' | '\n' | "\r\n"
let digit = ['0'-'9']
let lalpha = (['a'-'z'] | '_')
let ualpha = ['A'-'Z']
let alpha = (lalpha | ualpha)*
let id_body = (alpha | digit | '_')
let lid = lalpha id_body*
let uid = ualpha id_body*
let qid_body =
  ([^ '"' '\\' '\r' '\n'] | '\\' ['\\' '\'' '"' 't' 'b' 'r' ' '])*

(* for point-free actions *)
let lowercase = ['a'-'z' '\223'-'\246' '\248'-'\255' '_']
let uppercase = ['A'-'Z' '\192'-'\214' '\216'-'\222']
let identchar = ['A'-'Z' 'a'-'z' '_' '\192'-'\214' '\216'-'\246' '\248'-'\255' '0'-'9'] (* '\'' forbidden *)
let symbolchar =
  ['!' '$' '%' '&' '*' '+' '-' '.' '/' ':' '<' '=' '>' '?' '@' '^' '|' '~']
let op         =
  symbolchar+
  (* An approximation of OCaml's rules. *)
let whitespace = [ ' ' '\t' '\n' ]

rule main = parse
  | newline  { newline lexbuf main }
  | "(*"     { ocaml_comment (Position.get_pos lexbuf) lexbuf; main lexbuf }
  | "\""     { ocaml_string (Position.get_pos lexbuf) lexbuf; main lexbuf }
  | "'"      { ocaml_char lexbuf; main lexbuf }
  | "%token" { token_aliases lexbuf }
  | "%%"     { prologue := false; token lexbuf }
  | eof      { EOF }
  | _        { main lexbuf }

and token_aliases = parse
 | newline                                     { newline lexbuf token_aliases }
 | blank+                                      { token_aliases lexbuf }
 | (uid as t) blank* '"' (qid_body as a) '"'   { Hashtbl.add tokens a t; Hashtbl.add aliases t a; token_aliases lexbuf }
 | "(*"                                        { ocaml_comment (Position.get_pos lexbuf) lexbuf; token_aliases lexbuf }
 | "/*"                                        { c_comment (Position.get_pos lexbuf) lexbuf; token_aliases lexbuf }
 | "//" [^ '\r' '\n']*                         { token_aliases lexbuf }
 | "\""                                        { ocaml_string (Position.get_pos lexbuf) lexbuf; token_aliases lexbuf }
 | "'"                                         { ocaml_char lexbuf; token_aliases lexbuf }
 | "[@"                                        { ignore (attribute (Position.get_pos lexbuf) lexbuf); token_aliases lexbuf }
 | "%token"                                    { token_aliases lexbuf }
 | "%%"                                        { prologue := false; token lexbuf }
 | "%"                                         { main lexbuf }
 | eof                                         { EOF }
 | _                                           { token_aliases lexbuf }

and token = parse
  | newline   { newline lexbuf token }
  | "%%"      { EOF }
  | blank+    { token lexbuf }
  | "/*"      { c_comment (Position.get_pos lexbuf) lexbuf; token lexbuf }
  | "//"      { cpp_comment lexbuf }
  | "(*"      { ocaml_comment (Position.get_pos lexbuf) lexbuf; token lexbuf }
  | "{"       { ocaml_code (Position.get_pos lexbuf) lexbuf }
  | "<"       { pointfree_action (Position.get_pos lexbuf) lexbuf }
  | "("       { LPAR }
  | ")"       { RPAR }
  | "|"       { BAR }
  | ":"       { COLON }
  | "="       { EQ }
  | ":="      { COLONEQ }
  | "=="      { EQEQ }
  | ","       { COMMA }
  | ";"       { SEMICOLON }
  | "~"       { TILDE }
  | "_"       { UNDERSCORE }
  | "?"       { OPT }
  | "+"       { PLUS }
  | "*"       { STAR }
  | "%public" { PUBLIC }
  | "%inline" { INLINE }
  | "%prec"   { PREC }
  | "%merge"  { MERGE }
  | "let"     { LET }
  | "[@"      { attribute (Position.get_pos lexbuf) lexbuf }
  | eof       { EOF }
  | lid as s  { LID s }
  | uid as s  { UID s }
  | '"' (qid_body as s) '"' { QID s }
  | _ as c    { error lexbuf (sprintf "illegal character %C" c) }

and ocaml_code start = parse
  | newline { newline lexbuf (ocaml_code start) }
  | "(*"    { ocaml_comment (Position.get_pos lexbuf) lexbuf; ocaml_code start lexbuf }
  | "\""    { ocaml_string (Position.get_pos lexbuf) lexbuf; ocaml_code start lexbuf }
  | "'"     { ocaml_char lexbuf; ocaml_code start lexbuf }
  | "}"     { ACTION }
  | "{"     { ignore (ocaml_code (Position.get_pos lexbuf) lexbuf); ocaml_code start lexbuf}
  | eof     { error_at start "Ocaml action not terminated"}
  | _       { ocaml_code start lexbuf }

and ocaml_string start = parse
  | "\\"? newline  { newline lexbuf (ocaml_string start) }
  | "\\" _         { ocaml_string start lexbuf }
  | "\""           { () }
  | eof            { error_at start "Ocaml string not terminated" }
  | _              { ocaml_string start lexbuf }

and ocaml_char = parse
  | "\\"? newline "'"                                                 { new_line lexbuf }
  | [^ '\\' '\''] "'"
  | "\\" _ "'"
  | "\\" ['0'-'9'] ['0'-'9'] ['0'-'9'] "'"
  | "\\x" ['0'-'9' 'a'-'f' 'A'-'F'] ['0'-'9' 'a'-'f' 'A'-'F'] "'"
  | ""                                                                { () }

and pointfree_action start = parse
  | whitespace* (lowercase | uppercase | '`') (identchar | '.')* whitespace* ">"
  | whitespace* '(' op ')' whitespace* ">"
  | whitespace* ">" { POINTFREEACTION }
  | eof | _         { error_at start "Point-free action not terminated"}

and c_comment start = parse
  | newline { newline lexbuf (c_comment start) }
  | "*/"    { () }
  | eof     { error_at start "C-style comment not terminated" }
  | _       { c_comment start lexbuf}

and cpp_comment = parse
  | newline { newline lexbuf token }
  | eof     { EOF }
  | _       { cpp_comment lexbuf }

and ocaml_comment start = parse
  | newline { newline lexbuf (ocaml_comment start) }
  | "*)"    { () }
  | "(*"    { ocaml_comment (Position.get_pos lexbuf) lexbuf; ocaml_comment start lexbuf }
  | "\""    { ocaml_string (Position.get_pos lexbuf) lexbuf; ocaml_comment start lexbuf }
  | "'"     { ocaml_char lexbuf; ocaml_comment start lexbuf }
  | eof     { error_at start "Ocaml-style comment not terminated" }
  | _       { ocaml_comment start lexbuf}

and attribute start = parse
  | newline { newline lexbuf (attribute start) }
  | "]"     { ATTRIBUTE }
  | "["     { ignore (attribute (Position.get_pos lexbuf) lexbuf); attribute start lexbuf }
  | "{"     { ignore (ocaml_code (Position.get_pos lexbuf) lexbuf); attribute start lexbuf }
  | "\""    { ocaml_string (Position.get_pos lexbuf) lexbuf; attribute start lexbuf }
  | "'"     { ocaml_char lexbuf; attribute start lexbuf }
  | "(*"    { ocaml_comment (Position.get_pos lexbuf) lexbuf; attribute start lexbuf }
  | eof     { error_at start "Attribute not terminated" }
  | _       { attribute start lexbuf }

{
  let init () =
    prologue := true

  let lexer lexbuf =
    (if !prologue then main else token) lexbuf
}
