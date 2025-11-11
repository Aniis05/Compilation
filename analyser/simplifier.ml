(* Codez ici le simplificateur de termes.

    Tout comme pour le langage du cours, l’idée consiste à remplacer les termes constants par le résultat de leur calcul.

    Faites une sous-fonctions récursive pour les expressions et les statements.
    Ces fonction font un pattern matching sur leur argument et traitent chaque cas séparément. Elles renvoient un argument de même type que celui reçu.
    Par exemple : simplify_expression : Ast.expression -> Ast.expression

    Les cas minimaux attendus sont les cas sur les entiers, les flottants, les booléens, ainsi que les if dont le test est constant, et les for qui ne s’exécutent jamais.

    Deux points (entre autres) qui peuvent vous permettre d’aller plus loin :
      - les expressions ne peuvent pas faire d’effet de bord ici, ce qui permet de simplifier des expressions pas nécessairement constantes.
      - Les types composés (pixels, coordonnées et couleurs) peuvent également être simplifiés (e.g., (1,2) + (2,x) peut être simplifié en (3,2+x)).

    Vous détaillerez dans le rapport les différents cas que vous simplifiez dans votre simplificateur.
*)

open Ast

let rec simplify_expression expr =
  match expr with
  | Const_int _ -> expr
  | Const_real _ -> expr
  | Const_bool _ -> expr
  | Binary_operator (op, e1, e2, ann) -> (
      let simplified_e1 = simplify_expression e1 in
      let simplified_e2 = simplify_expression e2 in
      match (simplified_e1, simplified_e2) with
      | Const_int (n1, _), Const_int (n2, _) -> (
          match op with
          | Plus -> Const_int (n1 + n2, ann)
          | Minus -> Const_int (n1 - n2, ann)
          | Times -> Const_int (n1 * n2, ann)
          | Div -> Const_int (n1 / n2, ann)
          | Rem -> Const_int (n1 mod n2, ann)
          | _ -> Binary_operator (op, simplified_e1, simplified_e2, ann))
      | Const_real (r1, _), Const_real (r2, _) -> (
          match op with
          | Plus -> Const_real (r1 +. r2, ann)
          | Minus -> Const_real (r1 -. r2, ann)
          | Times -> Const_real (r1 *. r2, ann)
          | Div -> Const_real (r1 /. r2, ann)
          | _ ->
              Binary_operator (op, simplified_e1, simplified_e2, ann)
              (* Case where we have a binary op between a Const int and either a Coord or a Color *)
          )
      | Const_int (i, _), other -> (
          match other with
          | Coord (a, b, ann) -> (
              match (simplify_expression a, simplify_expression b) with
              | Const_int (x, xa), Const_int (y, ya) -> (
                  match op with
                  | Plus ->
                      Coord (Const_int (i + x, xa), Const_int (i + y, ya), ann)
                  | Minus ->
                      Coord (Const_int (i - x, xa), Const_int (i - y, ya), ann)
                  | Times ->
                      Coord (Const_int (i * x, xa), Const_int (i * y, ya), ann)
                  | Div ->
                      Coord
                        ( Const_real (float_of_int i /. float_of_int x, xa),
                          Const_real (float_of_int i /. float_of_int y, ya),
                          ann )
                  | Rem ->
                      Coord
                        (Const_int (i mod x, xa), Const_int (i mod y, ya), ann)
                  | _ -> Binary_operator (op, simplified_e1, simplified_e2, ann)
                  )
              | _, _ -> Binary_operator (op, simplified_e1, simplified_e2, ann))
          | Color (red, green, blue, ann) -> (
              match
                ( simplify_expression red,
                  simplify_expression green,
                  simplify_expression blue )
              with
              | Const_int (r, ra), Const_int (g, ga), Const_int (b, ba) -> (
                  match op with
                  | Plus ->
                      Color
                        ( Const_int (i + r, ra),
                          Const_int (i + g, ga),
                          Const_int (i + b, ba),
                          ann )
                  | Minus ->
                      Color
                        ( Const_int (i - r, ra),
                          Const_int (i - g, ga),
                          Const_int (i - b, ba),
                          ann )
                  | Times ->
                      Color
                        ( Const_int (i * r, ra),
                          Const_int (i * g, ga),
                          Const_int (i * b, ba),
                          ann )
                  | Div ->
                      Color
                        ( Const_int (i / r, ra),
                          Const_int (i / g, ga),
                          Const_int (i / b, ba),
                          ann )
                  | Rem ->
                      Color
                        ( Const_int (i mod r, ra),
                          Const_int (i mod g, ba),
                          Const_int (i mod b, ga),
                          ann )
                  | _ -> Binary_operator (op, simplified_e1, simplified_e2, ann)
                  )
              | _, _, _ ->
                  Binary_operator (op, simplified_e1, simplified_e2, ann))
          | _ -> Binary_operator (op, simplified_e1, simplified_e2, ann))
      | other, Const_int (i, _) -> (
          match other with
          | Coord (a, b, ann) -> (
              match (simplify_expression a, simplify_expression b) with
              | Const_int (x, xa), Const_int (y, ya) -> (
                  match op with
                  | Plus ->
                      Coord (Const_int (i + x, xa), Const_int (i + y, ya), ann)
                  | Minus ->
                      Coord (Const_int (x - i, xa), Const_int (y - i, ya), ann)
                  | Times ->
                      Coord (Const_int (i * x, xa), Const_int (i * y, ya), ann)
                  | Div ->
                      Coord
                        ( Const_real (float_of_int x /. float_of_int i, xa),
                          Const_real (float_of_int y /. float_of_int i, ya),
                          ann )
                  | Rem ->
                      Coord
                        (Const_int (x mod i, xa), Const_int (y mod i, ya), ann)
                  | _ -> Binary_operator (op, simplified_e1, simplified_e2, ann)
                  )
              | _, _ -> Binary_operator (op, simplified_e1, simplified_e2, ann))
          | Color (red, green, blue, ann) -> (
              match
                ( simplify_expression red,
                  simplify_expression green,
                  simplify_expression blue )
              with
              | Const_int (r, ra), Const_int (g, ga), Const_int (b, ba) -> (
                  match op with
                  | Plus ->
                      Color
                        ( Const_int (i + r, ra),
                          Const_int (i + g, ga),
                          Const_int (i + b, ba),
                          ann )
                  | Minus ->
                      Color
                        ( Const_int (r - i, ra),
                          Const_int (g - i, ga),
                          Const_int (b - i, ba),
                          ann )
                  | Times ->
                      Color
                        ( Const_int (i * r, ra),
                          Const_int (i * g, ga),
                          Const_int (i * b, ba),
                          ann )
                  | Div ->
                      Color
                        ( Const_int (r / i, ra),
                          Const_int (g / i, ga),
                          Const_int (b / i, ba),
                          ann )
                  | Rem ->
                      Color
                        ( Const_int (r mod i, ra),
                          Const_int (b mod i, ba),
                          Const_int (g mod i, ga),
                          ann )
                  | _ -> Binary_operator (op, simplified_e1, simplified_e2, ann)
                  )
              | _, _, _ ->
                  Binary_operator (op, simplified_e1, simplified_e2, ann))
          | _ -> Binary_operator (op, simplified_e1, simplified_e2, ann))
      | _, _ -> Binary_operator (op, simplified_e1, simplified_e2, ann))
  | Unary_operator (op, e, ann) -> (
      let simplified_e = simplify_expression e in
      match simplified_e with
      | Const_int (n, _) -> (
          match op with
          | Opposite -> Const_int (-n, ann)
          | Sin -> Const_real (sin (float_of_int n), ann)
          | Cos -> Const_real (cos (float_of_int n), ann)
          | Real_of_int -> Const_real (float_of_int n, ann)
          | _ -> Unary_operator (op, simplified_e, ann))
      | Const_real (r, _) -> (
          match op with
          | Opposite -> Const_real (-.r, ann)
          | Sin -> Const_real (sin r, ann)
          | Cos -> Const_real (cos r, ann)
          | _ -> Unary_operator (op, simplified_e, ann))
      | Const_bool (b, _) -> (
          match op with
          | Not -> Const_bool (not b, ann)
          | _ -> Unary_operator (op, simplified_e, ann))
      | _ -> Unary_operator (op, simplified_e, ann))
  | Field_accessor (field, e, ann) ->
      let simplified_e = simplify_expression e in
      Field_accessor (field, simplified_e, ann)
  | Append (hd, tl, ann) ->
      let simplified_hd = simplify_expression hd in
      let simplified_tl = simplify_expression tl in
      Append (simplified_hd, simplified_tl, ann)
  | _ -> expr

let rec simplify_statement stmt =
  match stmt with
  | Affectation (target, source, ann) ->
      let simplified_source = simplify_expression source in
      Affectation (target, simplified_source, ann)
  | Declaration _ -> stmt
  | IfThenElse (test, th, el, ann) -> (
      let simplified_test = simplify_expression test in
      match simplified_test with
      | Const_bool (true, _) -> simplify_statement th
      | Const_bool (false, _) -> simplify_statement el
      | _ ->
          IfThenElse
            (simplified_test, simplify_statement th, simplify_statement el, ann)
      )
  | For (name, start, last, step, body, ann) -> (
      let simplified_start = simplify_expression start in
      let simplified_last = simplify_expression last in
      match (simplified_start, simplified_last) with
      | Const_int (start_val, _), Const_int (last_val, _) ->
          if start_val > last_val then Block ([], ann)
          else For (name, simplified_start, simplified_last, step, body, ann)
      | _ -> stmt)
  | Foreach (name, list, body, ann) -> (
      let simplified_list = simplify_expression list in
      match simplified_list with
      | List ([], _) -> Block ([], ann)
      | _ -> Foreach (name, simplified_list, body, ann))
  | Block (l, ann) ->
      let simplified_statements = List.map simplify_statement l in
      Block (simplified_statements, ann)
  | _ -> stmt

let simplifier program =
  match program with
  | Program (arguments, body) ->
      let simplified_body = simplify_statement body in
      Program (arguments, simplified_body)
