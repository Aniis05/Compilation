{
  open Parser
  exception Error of string
}

let digit = ['0'-'9']
let alphanum = ['a'-'z' 'A'-'Z' '0'-'9' '_']
let hex_digit = ['0'-'9' 'A'-'F']

rule token = parse
  | "//" [^ '\n']* '\n' {Lexing.new_line lexbuf; token lexbuf}
  | "/*"              {commentary lexbuf}
  | [' ' '\t' '\r']   { token lexbuf }
  | '\n'              { Lexing.new_line lexbuf; token lexbuf }
  | "And"             { AND }
  | "Blue"            { BLUE }
  | "Bool"            { BOOL }
  | "Color"           { COLOR }
  | "Coord"           { COORD }
  | "Cos"             { COS }
  | "Draw"            { DRAW }
  | "Else"            { ELSE }
  | "False"           { FALSE }
  | "Floor"           { FLOOR }
  | "For"             { FOR }
  | "Foreach"         { FOREACH }
  | "From"            { FROM }
  | "Green"           { GREEN }
  | "Head"            { HEAD }
  | "If"              { IF }
  | "In"              { IN }
  | "Int"             { TYPE_INT }
  | "List"            { LIST }
  | "Not"             { NOT }
  | "Or"              { OR }
  | "Pixel"           { PIXEL }
  | "Print"           { PRINT }
  | "Real"            { TYPE_REAL }
  | "Real_of_int"     { REAL_OF_INT }
  | "Red"             { RED }
  | "Set"             { SET }
  | "Sin"             { SIN }
  | "Step"            { STEP }
  | "Tail"            { TAIL }
  | "To"              { TO }
  | "True"            { TRUE }
  | "X"               { X }
  | "Y"               { Y }
  | "Pi"              { PI(Float.pi) }
  | "$<"              { BLOCK_START}
  | ">$"              { BLOCK_END }
  | "+"               { ADD }
  | "-"               { SUB }
  | "*"               { MUL }
  | "/"               { DIV }
  | "%"               { MOD }
  | "="               { EQ }
  | "<>"              { NEQ }
  | "<="              { LEQ }
  | ">="              { GEQ }
  | "<"               { LT }
  | ">"               { GT }
  | ":"               { COLON }
  | "::"              { DOUBLE_COLON }
  | "."               { DOT }
  | "("               { LPAREN }
  | ")"               { RPAREN }
  | "["               { LBRACKET }
  | "]"               { RBRACKET }
  | ","               { COMMA }
  | ";"               { SEMICOLON }
  | eof               { EOF }
  | ("0x"  hex_digit+) as s { INT(try int_of_string s with Failure _ -> raise (Error(s))) }
  | (digit)+ as s     { INT(try int_of_string s with Failure _ ->(let pos = Lexing.lexeme_start_p lexbuf in raise (Error(Format.sprintf "Line %d, char %d ,Read: '%s'. It is not a valid integer" pos.pos_lnum (pos.pos_cnum - pos.pos_bol +1) s)) ))}
  | (digit)* "." (digit)+ as s { REAL(try float_of_string s with Failure _ -> raise (Error(s))) }
  | ['a'-'z'] (alphanum)* as s  { ID(s) }
  | _ as s            { let pos = Lexing.lexeme_start_p lexbuf in raise (Error(Format.sprintf "Line %d, char %d, Read: '%c'. It is not an acceptable character" pos.pos_lnum (pos.pos_cnum - pos.pos_bol +1) s)) }

and commentary = parse
    | '\n'      {Lexing.new_line lexbuf; commentary lexbuf}
    | "*/"      { token lexbuf }
    | _ { commentary lexbuf }
