  $ obelisk ../anonymous-nested.mly
  <id(X)> ::= X
  
  <foo> ::= A B
  
  <bar> ::= C D
  
  <phrase> ::= <id(<id(<foo> | <bar>)>)> <id(<foo> | <id(<bar>)>)> EOF
  
  

  $ obelisk ebnf ../anonymous-nested.mly
  foo ::= A B
  
  bar ::= C D
  
  phrase ::= id_0 id_2 EOF
  
  id_0 ::= id_1
  
  id_1 ::= foo | bar
  
  id_2 ::= foo | id_3
  
  id_3 ::= bar
  
  

  $ obelisk ../anonymous-param.mly
  <mixed_list(X, Y)> ::= (X | Y)*
  
  <phrase> ::= <mixed_list(A, B)> <mixed_list(C, D)> EOF
  
  

  $ obelisk ebnf ../anonymous-param.mly
  phrase ::= mixed_list_0 mixed_list_1 EOF
  
  mixed_list_0 ::= (A | B)*
  
  mixed_list_1 ::= (C | D)*
  
  

  $ obelisk ../pair-new-syntax.mly
  <pair(x, y)> ::= x y
  
  <fst(p)> ::= p
  
  <snd(p)> ::= p
  
  <main> ::= <pair(A, B)> <fst(<pair(A, B)>)> <snd(<pair(A, B)>)> C D EOF
  
  

  $ obelisk -i ../pair-new-syntax.mly
  <pair(x, y)> ::= x y
  
  <fst(p)> ::= p
  
  <snd(p)> ::= p
  
  <main> ::= <pair(A, B)> <fst(<pair(A, B)>)> <snd(<pair(A, B)>)> C D EOF
  
  

  $ obelisk ../parameterized-nonterminal.mly
  <a> ::= <b(A)>
  
  <b(X)> ::= <c(X)> <d>
  
  <d> ::= A
  
  <c(X)> ::= X
  
  

  $ obelisk ebnf ../parameterized-nonterminal.mly
  a ::= b_0
  
  d ::= A
  
  b_0 ::= c_0 d
  
  c_0 ::= A
  
  

  $ obelisk ../multi-token-alias-0.mly ../multi-token-alias-1.mly ../multi-token-alias-2.mly
  <atom> ::= '(' <term> ')'
           | INT
  
  <factor> ::= <factor> '*' <atom>
             | <factor> '/' <atom>
             | <atom>
  
  <term> ::= <term> '+' <factor>
           | <term> '-' <factor>
           | <factor>
  
  

  $ obelisk -noaliases ../multi-token-alias-0.mly ../multi-token-alias-1.mly ../multi-token-alias-2.mly
  <atom> ::= LPAREN <term> RPAREN
           | INT
  
  <factor> ::= <factor> MUL <atom>
             | <factor> DIV <atom>
             | <atom>
  
  <term> ::= <term> PLUS <factor>
           | <term> MINUS <factor>
           | <factor>
  
  

  $ obelisk latex ../forbid_end.mly | grep -i "endif"
  \gramcheck\ENDIF
  \NewDocumentCommand\ENDIF{s}{\def\tmp{ENDIF}\IfBooleanTF#1{\gramterm{\tmp}}{\tmp}}
  \gramcheck\endif
  \NewDocumentCommand\endif{s}{\def\tmp{endif}\IfBooleanTF#1{\gramnonterm{\tmp}}{\tmp}}
  \endif{}& \gramdef & \END*{}\\
    & \grambar &\ENDIF*{}

  $ obelisk latex -prefix my ../forbid_end.mly | grep -i "endif"
  \mygramcheck\myENDIF
  \NewDocumentCommand\myENDIF{s}{\def\tmp{ENDIF}\IfBooleanTF#1{\mygramterm{\tmp}}{\tmp}}
  \mygramcheck\myendif
  \NewDocumentCommand\myendif{s}{\def\tmp{endif}\IfBooleanTF#1{\mygramnonterm{\tmp}}{\tmp}}
  \myendif{}& \mygramdef & \myEND*{}\\
    & \mygrambar &\myENDIF*{}

  $ cat > char-literals.mly <<'EOF'
  > %{ let quote = '"' %}
  > %token A
  > %start <unit> main
  > %%
  > main: x { () }
  > x:
  >   | A { match c with '"' -> 1 | '{' -> 2 | '}' -> 3 | '\'' -> 4 | _ -> 0 }
  >   | A A { (* "*)" '"' *) fun (l : 'a list) -> l }
  > EOF
  $ obelisk char-literals.mly
  <main> ::= <x>
  
  <x> ::= A
        | A A
  
  

  $ cat > attribute-payloads.mly <<'EOF'
  > %token A B
  > %start <unit> main
  > %%
  > main [@rule "]"]:
  >   x [@string "]"] y [@char ']'] { () } [@comment (* ] *)] [@braces { ] }]
  > x: A {}
  > y: B {}
  > EOF
  $ obelisk attribute-payloads.mly
  <main> ::= <x> <y>
  
  <x> ::= A
  
  <y> ::= B
  
  

  $ cat > alias-strings.mly <<'EOF'
  > %token BACKSLASH "\\"
  > %token QUOTE "\""
  > %token APOSTROPHE "'"
  > %token ARROW "→"
  > %token A
  > %start <unit> main
  > %%
  > main: A "\\" "\"" "'" "→" A {}
  > EOF
  $ obelisk alias-strings.mly
  <main> ::= A '\\' '\"' ''' '→' A
  
  

  $ obelisk -noaliases alias-strings.mly
  <main> ::= A BACKSLASH QUOTE APOSTROPHE ARROW A
  
  

  $ cat > multi-line-token-aliases.mly <<'EOF'
  > %token
  >   PLUS "+" MINUS "-"
  >   TIMES"*"
  > %token <int> INT
  > %start <int> main
  > %%
  > main: INT "+" INT "-" INT "*" INT { 0 }
  > EOF
  $ obelisk -noaliases multi-line-token-aliases.mly
  <main> ::= INT PLUS INT MINUS INT TIMES INT
  
  

  $ cat > new-syntax-attributes.mly <<'EOF'
  > %token FOO BAR COMMA
  > %nonassoc P
  > %start <unit> main
  > %%
  > let main :=
  >   | y = FOO [@a]; b = BAR* [@b]; { () } [@c]
  >   | separated_list(COMMA, FOO) [@d]; %prec P { () } [@e]
  >   | BAR; { () } %prec P [@f]
  > EOF
  $ obelisk new-syntax-attributes.mly
  <main> ::= FOO BAR*
           | [FOO (COMMA FOO)*]
           | BAR
  
  

  $ cat > grouped-alternatives.mly <<'EOF'
  > %token A B C D E
  > %start <unit> main
  > %%
  > main:
  >   | A endrule(B {} | C {}) D { () }
  >   | midrule(B {} | C {}) { () }
  >   | pair(endrule(A {} | B {}), C) { () }
  >   | list(endrule(D {} | E {})) { () }
  > EOF
  $ obelisk grouped-alternatives.mly
  <main> ::= A (B | C) D
           | B | C
           | (A | B) C
           | (D | E)*
  
  

  $ obelisk ebnf grouped-alternatives.mly
  main ::= A (B | C) D
         | B | C
         | (A | B) C
         | (D | E)*
  
  

  $ cat > no-rules.mly <<'EOF'
  > %token A
  > %%
  > EOF
  $ obelisk latex -syntax no-rules.mly | grep settowidth
  \settowidth{\grammaxindent}{\synt{} \gramdef{} }

  $ cat > generated-name-clashes.mly <<'EOF'
  > %token A B C D
  > %start <unit> main
  > %%
  > main: f(A) f(B) f(C) f_0 f_1 {}
  > f(X): X {}
  > f_0: D {}
  > f_1: D {}
  > EOF
  $ obelisk ebnf generated-name-clashes.mly
  main ::= f_2 f_3 f_4 f_0 f_1
  
  f_0 ::= D
  
  f_1 ::= D
  
  f_2 ::= A
  
  f_3 ::= B
  
  f_4 ::= C
  
  

Parameters shadow global symbols, including across merged files.
  $ obelisk ../merge1.mly ../merge2.mly
  <foo> ::= epsilon
  
  <liste(X1)> ::= A <foo> X1
                | X1 <X> <liste(X1)>
  
  <main> ::= <liste(B)>
  
  <X> ::= C
  
  
  $ obelisk latex ../merge1.mly ../merge2.mly | grep 'liste{}(' | grep gramdef
  \liste{}(X1)& \gramdef & \A*{} \foo*{} X1\\
  \main{}& \gramdef & \gramfunc{\liste{}(\B*{})}

  $ cat > parameter-shadows-token.mly <<'EOF'
  > %token X "x" Y
  > %start <unit> main
  > %%
  > main: r(Y) X {}
  > r(X): X {}
  > EOF
  $ obelisk parameter-shadows-token.mly
  <main> ::= <r(Y)> 'x'
  
  <r(X)> ::= X
  
  
  $ obelisk latex parameter-shadows-token.mly | grep '& \\gramdef'
  \main{}& \gramdef & \gramfunc{\r{}(\Y*{})} \X*{}
  \r{}(X)& \gramdef & X

  $ cat > html-special-aliases.mly <<'EOF'
  > %token LT "<" AND "&&" TAG "<b>" AMP "&amp;"
  > %start <unit> main
  > %%
  > main: LT AND TAG AMP {}
  > EOF
  $ obelisk html -nocss html-special-aliases.mly | grep -A3 '<td>'
          <td>'&lt;'
          '&amp;&amp;'
          '&lt;b&gt;'
          '&amp;amp;'</td>

A %public rule defined in several files is a single rule.
  $ obelisk ../public-1.mly ../public-2.mly
  <a> ::= T
        | U
  
  <s> ::= T
  
  
  $ obelisk ebnf ../merge1.mly ../merge2.mly
  foo ::= 
  
  main ::= liste_0
  
  X ::= C
  
  liste_0 ::= A foo B
            | B X liste_0
  
  
A private rule also defined in another file is renamed after its file.
  $ obelisk ../private-and-public-1.mly ../private-and-public-2.mly ../private-and-public-3.mly
  <a> ::= epsilon
  
  <___private_and_public_2_a> ::= C
  
  <c> ::= <___private_and_public_2_a>
  
  <b> ::= <a> <c>
  
  

  $ cat > private-1.mly <<'EOF'
  > %token C
  > %%
  > b: a w(C) {}
  > a: C {}
  > w(a): a a {}
  > EOF
  $ cat > private-2.mly <<'EOF'
  > %token D
  > %%
  > %public c: a private_2_a {}
  > a: D {}
  > private_2_a: D {}
  > EOF
  $ obelisk private-1.mly private-2.mly
  <b> ::= <private_1_a> <w(C)>
  
  <private_1_a> ::= C
  
  <w(a)> ::= a a
  
  <c> ::= <private_2_a1> <private_2_a>
  
  <private_2_a1> ::= D
  
  <private_2_a> ::= D
  
  

In plain modes, -width sets the line width (default 80, 0 for no wrapping).
  $ obelisk ebnf -width 40 ../../src/parser.mly | grep -A4 '^old_rule'
  old_rule ::= flags? ident ATTRIBUTE*
               parameters_0 COLON
               optional_bar group
               (BAR group)*
               merge_function? SEMICOLON*
  $ obelisk ebnf -width 120 ../../src/parser.mly | grep -A1 '^old_rule'
  old_rule ::= flags? ident ATTRIBUTE* parameters_0 COLON optional_bar group (BAR group)* merge_function? SEMICOLON*
  
  $ obelisk ebnf -width 0 ../../src/parser.mly | grep -A1 '^old_rule'
  old_rule ::= flags? ident ATTRIBUTE* parameters_0 COLON optional_bar group (BAR group)* merge_function? SEMICOLON*
  

Alternatives stay aligned after a long rule name.
  $ cat > long-name.mly <<'EOF'
  > %token AAAAAAAAAA BBBBBBBBBB CCCCCCCCCC DDDDDDDDDD EEEEEEEEEE FFFFFFFFFF
  > %%
  > a_rule_with_a_name_long_enough_to_open_its_box_past_column_seventy:
  >   | AAAAAAAAAA BBBBBBBBBB CCCCCCCCCC DDDDDDDDDD EEEEEEEEEE FFFFFFFFFF {}
  >   | BBBBBBBBBB {}
  > EOF
  $ obelisk -width 120 long-name.mly
  <a_rule_with_a_name_long_enough_to_open_its_box_past_column_seventy> ::= AAAAAAAAAA BBBBBBBBBB CCCCCCCCCC DDDDDDDDDD
                                                                           EEEEEEEEEE FFFFFFFFFF
                                                                         | BBBBBBBBBB
  
  
  $ obelisk -width 0 long-name.mly
  <a_rule_with_a_name_long_enough_to_open_its_box_past_column_seventy> ::= AAAAAAAAAA BBBBBBBBBB CCCCCCCCCC DDDDDDDDDD EEEEEEEEEE FFFFFFFFFF
                                                                         | BBBBBBBBBB
  
  

The width must be non-negative, and is not an option of the LaTeX and HTML modes.
  $ obelisk -width -1 long-name.mly 2>&1 | head -1 | sed -E 's/^.*obelisk(\.exe)?: /obelisk: /'
  obelisk: -width expects a non-negative integer.
  $ obelisk latex -width 100 long-name.mly 2>&1 | head -1 | sed -E 's/^.*obelisk(\.exe)?: /obelisk: /'
  obelisk: unknown option '-width'.
  $ obelisk html -width 100 long-name.mly 2>&1 | head -1 | sed -E 's/^.*obelisk(\.exe)?: /obelisk: /'
  obelisk: unknown option '-width'.
