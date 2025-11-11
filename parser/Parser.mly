%{
    open Ast

    (*Le parseur doit générer des Ast.program.
    Pour les annotation, il vous suffit de créer l’annotation avec [Annotation.create $loc] qui sera ce qu’il vous faut dans tous les cas : $loc est un paramètre qui correspond aux positions délimitant la chaîne de caractères parsée par la règle où il est utilisé, ce qui est exactement ce qu’il faut mettre dans l’annotation.*)
%}

%token AND
%token BLUE
%token BOOL
%token COLOR
%token COORD
%token COS
%token DRAW
%token ELSE
%token FALSE
%token FLOOR
%token FOR
%token FOREACH
%token FROM
%token GREEN
%token HEAD
%token <string> ID
%token IF
%token IN
%token <int> INT
%token TYPE_INT
%token LIST
%token NOT
%token OR
%token PIXEL
%token PRINT
%token <float> REAL
%token REAL_OF_INT
%token TYPE_REAL
%token RED
%token SET
%token SIN
%token STEP
%token TAIL
%token TO
%token TRUE
%token X
%token Y
%token <float> PI
%token BLOCK_START
%token BLOCK_END
%token ADD
%token SUB
%token MUL
%token DIV
%token MOD
%token EQ
%token NEQ
%token LEQ
%token GEQ
%token LT
%token GT
%token COLON
%token DOUBLE_COLON
%token DOT
%token LPAREN
%token RPAREN
%token LBRACKET
%token RBRACKET
%token COMMA
%token SEMICOLON
%token EOF

%left OR
%left AND
%nonassoc EQ NEQ LT GT LEQ GEQ
%left ADD SUB
%left MUL DIV MOD

%start <Ast.program> main

%%

main:
| EOF { Program([], Block([], Annotation.create $loc))}
| p = program EOF { p }

program:
| LT a_list = arg_list GT s = statement { Program(a_list, s) }
| s = statement { Program([], s) }

arg_list:
| a_list = arg_list a = argument SEMICOLON { a :: a_list }
| a_list = arg_list a = argument { a :: a_list }
| a = argument SEMICOLON { [a] }
| { [] }

argument:
| t = type_expression COLON id = ID { Argument(id, t, Annotation.create $loc) }


statement:
| SET LPAREN e1 = expression COMMA e2 = expression RPAREN { Affectation(e1, e2, Annotation.create $loc) }
| t = type_expression COLON id = ID { Declaration(id, t, Annotation.create $loc) }
| BLOCK_START s_list = statement_list BLOCK_END { Block(s_list, Annotation.create $loc) }
| IF LPAREN e = expression RPAREN s1 = statement ELSE s2 = statement { IfThenElse(e, s1, s2, Annotation.create $loc) }
| IF LPAREN e = expression RPAREN s = statement { IfThenElse(e, s, Nop, Annotation.create $loc) }
| FOR id = ID FROM e1 = expression TO e2 = expression STEP e3 = expression s = statement { For(id, e1, e2, e3, s, Annotation.create $loc) }
| FOREACH id = ID IN e = expression s = statement { Foreach(id, e, s, Annotation.create $loc) }
| DRAW LPAREN e = expression RPAREN { Draw_pixel(e, Annotation.create $loc) }
| PRINT LPAREN e = expression RPAREN { Print(e, Annotation.create $loc) }
| SEMICOLON { Nop }

statement_list:
| { [] }
| s = statement { [s] }
| s_list = statement_list s = statement { s::s_list }


expression:
| i = INT { Const_int(i, Annotation.create $loc) }
| r = REAL { Const_real(r, Annotation.create $loc) }
| PI { Const_real(Float.pi, Annotation.create $loc) }
| TRUE { Const_bool(true, Annotation.create $loc) }
| FALSE { Const_bool(false, Annotation.create $loc) }
| id = ID { Variable(id, Annotation.create $loc) }
| COORD LPAREN e1 = expression COMMA e2 = expression RPAREN { Coord(e1, e2, Annotation.create $loc) }
| COLOR LPAREN e1 = expression COMMA e2 = expression COMMA e3 = expression RPAREN { Color(e1, e2, e3, Annotation.create $loc) }
| PIXEL LPAREN e1 = expression COMMA e2 = expression RPAREN { Pixel(e1, e2, Annotation.create $loc) }
| e1 = expression b = binary_operator e2 = expression { Binary_operator(b, e1, e2, Annotation.create $loc) }
| u = unary_operator e = expression { Unary_operator(u, e, Annotation.create $loc) }
| e = expression DOT f = field_accessor { Field_accessor(f, e, Annotation.create $loc) }
| LBRACKET e_list = expression_list RBRACKET { List(e_list, Annotation.create $loc) }
| e1 = expression DOUBLE_COLON e2 = expression { Append(e1, e2, Annotation.create $loc) }
| LPAREN e = expression RPAREN { e }

expression_list:
| { [] }
| e = expression { [e] }
| e_list = expression_list COMMA e = expression { e::e_list }


%inline binary_operator:
| ADD { Plus }
| SUB { Minus }
| MUL { Times }
| DIV { Div }
| MOD { Rem }
| AND { And }
| OR { Or }
| EQ { Equal }
| NEQ { Diff }
| LT { Lt }
| GT { Gt }
| LEQ { Leq }
| GEQ { Geq }

%inline unary_operator:
| SUB { Opposite }
| NOT { Not }
| HEAD { Head }
| TAIL { Tail }
| FLOOR { Floor }
| REAL_OF_INT { Real_of_int }
| COS { Cos }
| SIN { Sin }

type_expression:
| TYPE_INT { Type_int }
| TYPE_REAL { Type_real }
| BOOL { Type_bool }
| COORD { Type_coord }
| COLOR { Type_color }
| PIXEL { Type_pixel }
| LIST LPAREN t = type_expression RPAREN { Type_list(t) }


field_accessor:
| COLOR { Color_field }
| COORD { Coord_field }
| X { X_field }
| Y { Y_field }
| RED { Red_field }
| GREEN { Green_field }
| BLUE { Blue_field }


