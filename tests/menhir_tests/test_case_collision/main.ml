open Test_case_collision_ast

module Lexer = Test_case_collision_lexer
module Parser = Test_case_collision_parser
module PP = Test_case_collision_parser_pp

let () =
  let input = Lexing.from_string "\r\n-- hello\r\n" in
  assert (Parser.line_start Lexer.token input = Line_comment "-- hello\r\n");
  assert (input.lex_curr_p.pos_lnum = 3);
  match Lexer.token (Lexing.from_string "---") with
  | exception Lexer.Error "unterminated comment" -> ()
  | _ -> assert false

let _parse_ty : Lexing.lexbuf -> ty = Parser.ty_start Lexer.token

let _pp_ty : ty -> PPrint.document = PP.pp_ty PPrint.empty
let pp_raw_ty = PP.pp_raw_ty PPrint.empty

let () =
  let item = Tag_x, Ty_unit in
  let buf = Buffer.create 64 in
  PPrint.ToBuffer.compact buf (pp_raw_ty (Ty_sums [item; item]));
  assert (Buffer.contents buf = "Ty_sums([(Tag_x,Ty_unit);(Tag_x,Ty_unit)])");
  Buffer.clear buf;
  PPrint.ToBuffer.compact buf (pp_raw_ty (Ty_names (Tag_x, Tag_x, Tag_x, Ty_unit)));
  assert (Buffer.contents buf = "Ty_names(Tag_x,Tag_x,Tag_x,Ty_unit)");
  let parse s = _parse_ty (Lexing.from_string s) in
  let fields = String.concat " " (List.init 20000 (fun _ -> "x : unit")) in
  assert (parse ("fields (" ^ fields ^ ")") = Ty_fields (List.init 20000 (fun _ -> item)));
  assert (parse "triples (x : unit , sums ())" = Ty_triples [Tag_x, Ty_unit, Ty_sums []]);
  let rec nest n t =
    if n = 0 then t else nest (n - 1) (Ty_sum (Tag_x, Ty_sums [Tag_x, t]))
  in
  ignore (pp_raw_ty (nest 20000 Ty_unit));
  ignore (pp_raw_ty (Ty_sums (List.init 20000 (fun _ -> item))))
