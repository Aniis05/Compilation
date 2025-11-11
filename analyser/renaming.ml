open Util
open Ast

let fresh_id name_counter id =
  match Environment.get name_counter id with
  | Some counter ->
    counter := !counter + 1; 
    Printf.sprintf "%s_%d" id !counter 
  | None ->
    Environment.add name_counter id (ref 0); 
    Printf.sprintf "%s_0" id 

let rename_argument name_counter (Argument (id, typ, ann)) =
      let new_id = fresh_id name_counter id in
      Argument (new_id, typ, ann)

let rec rename_expression name_counter exp =
  match exp with
  | Variable (id, ann) -> Variable (fresh_id name_counter id, ann)
  | Binary_operator (op, e1, e2, ann) ->
    Binary_operator (op, rename_expression name_counter e1, rename_expression name_counter e2, ann)
  | Unary_operator (op, e, ann) ->
    Unary_operator (op, rename_expression name_counter e, ann)
  | _ -> exp 



let rec rename_statement name_counter stmt =
   let rename_block name_counter stmts =
     let new_name_counter = Environment.copy name_counter in
     List.map (rename_statement new_name_counter) stmts
   in
   match stmt with
   | Declaration (id, typ, ann) -> Declaration (fresh_id name_counter id, typ, ann)
   | Block (stmts, ann) -> Block (rename_block name_counter stmts, ann)
   | IfThenElse (test, stmt1, stmt2, ann) ->
     let renamed_stmt1 = Block (rename_block name_counter [stmt1], ann) in
     let renamed_stmt2 = Block (rename_block name_counter [stmt2], ann) in
     IfThenElse (rename_expression name_counter test, renamed_stmt1, renamed_stmt2, ann)
   | For (id, e1, e2, e3, body, ann) ->
     let body_block = Block (rename_block name_counter [body], ann) in
     For (fresh_id name_counter id,
          rename_expression name_counter e1,
          rename_expression name_counter e2,
          rename_expression name_counter e3,
          body_block, ann)
   | Foreach (id, test, body, ann) ->
     let body_block = Block (rename_block name_counter [body], ann) in
     Foreach (fresh_id name_counter id,
              rename_expression name_counter test,
              body_block, ann)
   | _ -> stmt
 

 
let rename_program (Program (args, body)) =
      let name_counter = Environment.new_environment () in
      let renamed_args = List.map (fun arg -> rename_argument name_counter arg) args in
      let renamed_body = rename_statement name_counter body in
      Program (renamed_args, renamed_body) 
    
let renaming program =
      rename_program program