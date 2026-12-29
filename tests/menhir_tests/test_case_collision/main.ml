open Test_case_collision_ast

module Lexer = Test_case_collision_lexer
module Parser = Test_case_collision_parser
module PP = Test_case_collision_parser_pp

let _parse_ty : Lexing.lexbuf -> ty = Parser.ty_start Lexer.token

let _pp_ty : ty -> PPrint.document = PP.pp_ty

let () =
  let item = Tag_x, Ty_unit in
  let buf = Buffer.create 64 in
  PPrint.ToBuffer.compact buf (PP.pp_raw_ty (Ty_sums [item; item]));
  assert (Buffer.contents buf = "Ty_sums([(Tag_x,Ty_unit);(Tag_x,Ty_unit)])");
  let rec nest n t =
    if n = 0 then t else nest (n - 1) (Ty_sum (Tag_x, Ty_sums [Tag_x, t]))
  in
  ignore (PP.pp_raw_ty (nest 20000 Ty_unit));
  ignore (PP.pp_raw_ty (Ty_sums (List.init 20000 (fun _ -> item))))
