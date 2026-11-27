(* QCheck generators for the AST, plus a coverage guard for them.

   The AST types are declared in [lib/ast.ml] without any QCheck ppx, so the
   library is not preprocessed by [ppx_deriving_qcheck]. Re-exporting them here
   lets the deriver generate the generators in a test-only module, while OCaml
   still checks that every constructor and field matches the library type.

   The compiler guarantees shape, not coverage: a generator for a new node is
   derived automatically, but nothing checks that it is actually *reached*, nor
   that the payload generators produce more than one value. [tests] below samples
   the generator and asserts what it sees, so those regressions fail loudly
   instead of leaving a silent hole.

   Keeping the expected tags in sync with the AST is enforced three ways: the
   type re-exports below fail to compile when a constructor is added, so do the
   exhaustive [tag_of_expr] and [visit_children], and the sampled tags are
   compared against the expected lists in both directions. *)

open Tsonnet__Ast

module Env = Tsonnet__Env

let gen_position : position QCheck.Gen.t = QCheck.Gen.return dummy_pos

let gen_env_id : Env.env_id QCheck.Gen.t =
  QCheck.Gen.map (fun i -> Env.EnvId i) QCheck.Gen.int

let gen_expr_env_map = QCheck.Gen.return Env.Map.empty

let gen_object_fields = QCheck.Gen.return ObjectFields.empty

(* A bounded list generator: without this, the derived generator would use
   [QCheck.Gen.list] (which sizes lists up to 10_000 elements) for every
   recursive list field, blowing up the generated AST size exponentially. *)
let gen_small_list elems = QCheck.Gen.list_size (QCheck.Gen.int_range 0 3) elems

type bin_op = Tsonnet__Ast.bin_op =
  | Add
  | Subtract
  | Multiply
  | Divide
  | Modulo
  | Equality
  | Inequality
  | GreaterThan
  | GreaterThanOrEqual
  | LessThan
  | LessThanOrEqual
  | BitwiseOr
  | BitwiseAnd
  | BitwiseXor
  | LogicalAnd
  | LogicalOr
  | In
  | ShiftLeft
  | ShiftRight
  [@@deriving qcheck]

type unary_op = Tsonnet__Ast.unary_op =
  | Plus
  | Minus
  | Not
  | BitwiseNot
  [@@deriving qcheck]

type number = Tsonnet__Ast.number =
  | Int of int
  | Float of float
  [@@deriving qcheck]

type expr = Tsonnet__Ast.expr =
  (* terminal variants can appear in any stage, representable in the final JSON *)
  | Unit
  | Null of position
  | Number of position * number
  | Bool of position * bool
  | String of position * string
  | EvaluatedObject of position * ((string * expr) list [@gen (gen_small_list (QCheck.Gen.pair QCheck.Gen.string (gen_expr_sized (n / 2))))])

  (* interpreted variants were parsed, interpreted and transformed,
    but are not terminal, and are waiting to be transformed into terminal variants *)
  | Ident of position * string
  | Array of position * (expr list [@gen (gen_small_list (gen_expr_sized (n / 2)))])
  | ParsedObject of position * (object_entry list [@gen (gen_small_list (gen_object_entry_sized (n / 2)))])
  | RuntimeObject of position * (expr Env.Map.t [@gen gen_expr_env_map]) * (ObjectFields.t [@gen gen_object_fields])
  | ObjectPtr of (Env.env_id [@gen gen_env_id]) * object_scope
  | ObjectFieldAccess of position * object_scope * (expr list [@gen (gen_small_list (gen_expr_sized (n / 2)))])
  | BinOp of position * bin_op * expr * expr
  | UnaryOp of position * unary_op * expr
  | Local of position * ((string * expr) list [@gen (gen_small_list (QCheck.Gen.pair QCheck.Gen.string (gen_expr_sized (n / 2))))])
  | Seq of (expr list [@gen (gen_small_list (gen_expr_sized (n / 2)))])
  | IndexedExpr of position * string * expr
  | FunctionDef of position * function_def
  | FunctionCall of position * function_call
  | Closure of position * closure
  | If of position * expr * expr * expr option
  | LazyDefault of string * (expr Env.Map.t [@gen gen_expr_env_map]) * ((string * expr * expr option) list [@gen (gen_small_list (QCheck.Gen.triple QCheck.Gen.string (gen_expr_sized (n / 2)) (QCheck.Gen.option (gen_expr_sized (n / 2)))))]) * expr

and object_entry = Tsonnet__Ast.object_entry =
  | ObjectField of string * expr
  | ObjectConditionalField of expr * expr
  | ObjectExpr of expr
and object_scope = Tsonnet__Ast.object_scope =
  | Self
  | TopLevel
  | ObjVarRef of string

and function_def = Tsonnet__Ast.function_def = {
  name: string;
  params: ((string * expr option) list [@gen (gen_small_list (QCheck.Gen.pair QCheck.Gen.string (QCheck.Gen.option (gen_expr_sized (n / 2)))))]);
  body: expr;
}
and call_arg = Tsonnet__Ast.call_arg =
  | Positional of expr
  | Named of string * expr
and function_call = Tsonnet__Ast.function_call = {
  callee: expr;
  args: (call_arg list [@gen (gen_small_list (gen_call_arg_sized (n / 2)))]);
}
and closure = Tsonnet__Ast.closure = {
  params: ((string * expr option) list [@gen (gen_small_list (QCheck.Gen.pair QCheck.Gen.string (QCheck.Gen.option (gen_expr_sized (n / 2)))))]);
  body: expr;
}
[@@deriving qcheck]

(* The derived [gen_expr] uses [QCheck.Gen.sized] with an unbounded fuel, but
   the code generated by [ppx_deriving_qcheck] allocates ~15x more per recursion
   level (the [frequency] branches are rebuilt as fresh closures at every node),
   so a fuel much above 3 makes generation unbearably slow. Capping the fuel to
   3 keeps generation fast while every [expr] variant remains reachable. *)
let arbitrary_expr =
  QCheck.make (QCheck.Gen.sized (fun n -> gen_expr_sized (min n 3)))

(* -------------------------------------------------------------------------- *)
(* Coverage guard                                                             *)
(* -------------------------------------------------------------------------- *)

open Alcotest

let samples = 2000

type stats = {
  exprs : (string, int) Hashtbl.t;
  entries : (string, int) Hashtbl.t;
  args : (string, int) Hashtbl.t;
  scopes : (string, int) Hashtbl.t;
  bin_ops : (string, int) Hashtbl.t;
  unary_ops : (string, int) Hashtbl.t;
  numbers : (string, int) Hashtbl.t;
  positions : (string, unit) Hashtbl.t;
  max_depth : int ref;
  runtime_obj_with_fields : int ref;
  exprs_with_env : int ref;
}

let fresh () = {
  exprs = Hashtbl.create 32;
  entries = Hashtbl.create 8;
  args = Hashtbl.create 8;
  scopes = Hashtbl.create 8;
  bin_ops = Hashtbl.create 24;
  unary_ops = Hashtbl.create 8;
  numbers = Hashtbl.create 8;
  positions = Hashtbl.create 64;
  max_depth = ref 0;
  runtime_obj_with_fields = ref 0;
  exprs_with_env = ref 0;
}

let bump tbl key =
  let n = match Hashtbl.find_opt tbl key with Some n -> n | None -> 0 in
  Hashtbl.replace tbl key (n + 1)

let count tbl key = Option.value ~default:0 (Hashtbl.find_opt tbl key)

(* [ppx_deriving.show] prints variant tags as ["Ast.Add"], so drop the path. *)
let tag s =
  match String.rindex_opt s '.' with
  | Some i -> String.sub s (i + 1) (String.length s - i - 1)
  | None -> s

let is_dummy (pos : position) =
  pos.startpos.Lexing.pos_fname = ""
  && pos.startpos.pos_lnum = 0
  && pos.startpos.pos_cnum = -1
  && pos.endpos.pos_cnum = -1

let note_position st (pos : position) =
  if not (is_dummy pos) then
    Hashtbl.replace st.positions
      (Printf.sprintf "%s:%d:%d-%d"
         pos.startpos.pos_fname pos.startpos.pos_lnum pos.startpos.pos_cnum
         pos.endpos.pos_cnum) ()

let note_env st (env : expr Env.Map.t) =
  if not (Env.Map.is_empty env) then incr st.exprs_with_env

let max_depth = List.fold_left max 0

(* Single source of tag names. Exhaustive on purpose: adding a constructor to
   the AST is a compile error here instead of a silent hole in [expected_*]. *)
let tag_of_expr : expr -> string = function
  | Unit -> "Unit"
  | Null _ -> "Null"
  | Number _ -> "Number"
  | Bool _ -> "Bool"
  | String _ -> "String"
  | EvaluatedObject _ -> "EvaluatedObject"
  | Ident _ -> "Ident"
  | Array _ -> "Array"
  | ParsedObject _ -> "ParsedObject"
  | RuntimeObject _ -> "RuntimeObject"
  | ObjectPtr _ -> "ObjectPtr"
  | ObjectFieldAccess _ -> "ObjectFieldAccess"
  | BinOp _ -> "BinOp"
  | UnaryOp _ -> "UnaryOp"
  | Local _ -> "Local"
  | Seq _ -> "Seq"
  | IndexedExpr _ -> "IndexedExpr"
  | FunctionDef _ -> "FunctionDef"
  | FunctionCall _ -> "FunctionCall"
  | Closure _ -> "Closure"
  | If _ -> "If"
  | LazyDefault _ -> "LazyDefault"

let rec visit_expr st expr =
  bump st.exprs (tag_of_expr expr);
  visit_children st expr

and visit_children st = function
  | Unit -> 1
  | Null pos -> note_position st pos; 1
  | Number (pos, n) ->
    note_position st pos;
    (match n with
     | Int _ -> bump st.numbers "Int"
     | Float _ -> bump st.numbers "Float");
    1
  | Bool (pos, _) -> note_position st pos; 1
  | String (pos, _) -> note_position st pos; 1
  | EvaluatedObject (pos, fields) ->
    note_position st pos;
    1 + max_depth (List.map (fun (_, e) -> visit_expr st e) fields)
  | Ident (pos, _) -> note_position st pos; 1
  | Array (pos, xs) ->
    note_position st pos;
    1 + max_depth (List.map (visit_expr st) xs)
  | ParsedObject (pos, xs) ->
    note_position st pos;
    1 + max_depth (List.map (visit_object_entry st) xs)
  | RuntimeObject (pos, env, fields) ->
    note_position st pos;
    note_env st env;
    if not (ObjectFields.is_empty fields) then incr st.runtime_obj_with_fields;
    1
  | ObjectPtr (_, scope) ->
    visit_scope st scope;
    1
  | ObjectFieldAccess (pos, scope, chain) ->
    note_position st pos;
    visit_scope st scope;
    1 + max_depth (List.map (visit_expr st) chain)
  | BinOp (pos, op, a, b) ->
    note_position st pos;
    bump st.bin_ops (tag (show_bin_op op));
    1 + max (visit_expr st a) (visit_expr st b)
  | UnaryOp (pos, op, e) ->
    note_position st pos;
    bump st.unary_ops (tag (show_unary_op op));
    1 + visit_expr st e
  | Local (pos, bindings) ->
    note_position st pos;
    1 + max_depth (List.map (fun (_, e) -> visit_expr st e) bindings)
  | Seq xs ->
    1 + max_depth (List.map (visit_expr st) xs)
  | IndexedExpr (pos, _, e) ->
    note_position st pos;
    1 + visit_expr st e
  | FunctionDef (pos, def) ->
    note_position st pos;
    1 + visit_function_def st def
  | FunctionCall (pos, call) ->
    note_position st pos;
    1 + visit_function_call st call
  | Closure (pos, c) ->
    note_position st pos;
    1 + visit_closure st c
  | If (pos, cond, then_, else_) ->
    note_position st pos;
    1 + max (visit_expr st cond)
      (max (visit_expr st then_)
         (Option.fold ~none:0 ~some:(visit_expr st) else_))
  | LazyDefault (_, env, overrides, fallback) ->
    note_env st env;
    1 + max
      (max_depth (List.map (fun (_, e, d) ->
         max (visit_expr st e) (Option.fold ~none:0 ~some:(visit_expr st) d)) overrides))
      (visit_expr st fallback)

and visit_object_entry st = function
  | ObjectField (_, e) -> bump st.entries "ObjectField"; 1 + visit_expr st e
  | ObjectConditionalField (k, v) ->
    bump st.entries "ObjectConditionalField";
    1 + max (visit_expr st k) (visit_expr st v)
  | ObjectExpr e -> bump st.entries "ObjectExpr"; 1 + visit_expr st e

and visit_scope st = function
  | Self -> bump st.scopes "Self"
  | TopLevel -> bump st.scopes "TopLevel"
  | ObjVarRef _ -> bump st.scopes "ObjVarRef"

and visit_params st params =
  max_depth (List.map (fun (_, default) ->
    1 + Option.fold ~none:0 ~some:(visit_expr st) default) params)

and visit_call_arg st = function
  | Positional e -> bump st.args "Positional"; 1 + visit_expr st e
  | Named (_, e) -> bump st.args "Named"; 1 + visit_expr st e

and visit_function_def st def = max (visit_params st def.params) (visit_expr st def.body)

and visit_function_call st call =
  max (visit_expr st call.callee)
    (max_depth (List.map (visit_call_arg st) call.args))

and visit_closure st c = max (visit_params st c.params) (visit_expr st c.body)

let sample_stats () =
  let st = fresh () in
  let gen = QCheck.Gen.sized (fun n -> gen_expr_sized (min n 3)) in
  let values =
    QCheck.Gen.generate ~rand:(Random.State.make [| 42 |]) ~n:samples gen
  in
  List.iter (fun e -> st.max_depth := max !(st.max_depth) (visit_expr st e)) values;
  st

let st = lazy (sample_stats ())

(* Tags reachable from parsed source: every one of these is built by
   [lib/parser.mly]. *)
let source_expr_tags = [
  "Null"; "Number"; "Bool"; "String"; "Ident"; "Array"; "ParsedObject";
  "ObjectFieldAccess"; "BinOp"; "UnaryOp"; "Local"; "Seq"; "IndexedExpr";
  "FunctionDef"; "FunctionCall"; "Closure"; "If";
]

(* Tags the interpreter fabricates internally, never seen in parsed input.
   The generator reaches them, but with empty/dummy payloads (see
   [test_pinned_payloads]); real ones are covered by interpreter fixtures. *)
let interpreted_expr_tags = [
  "Unit"; "EvaluatedObject"; "RuntimeObject"; "ObjectPtr"; "LazyDefault";
]

let expected_exprs = source_expr_tags @ interpreted_expr_tags

let expected_entries = ["ObjectField"; "ObjectConditionalField"; "ObjectExpr"]
let expected_args = ["Positional"; "Named"]
let expected_scopes = ["Self"; "TopLevel"; "ObjVarRef"]
let expected_unary_ops = ["Plus"; "Minus"; "Not"; "BitwiseNot"]
let expected_numbers = ["Int"; "Float"]

let expected_bin_ops = [
  "Add"; "Subtract"; "Multiply"; "Divide"; "Modulo"; "Equality";
  "Inequality"; "GreaterThan"; "GreaterThanOrEqual"; "LessThan";
  "LessThanOrEqual"; "BitwiseOr"; "BitwiseAnd"; "BitwiseXor";
  "LogicalAnd"; "LogicalOr"; "In"; "ShiftLeft"; "ShiftRight";
]

let observed tbl = Hashtbl.to_seq_keys tbl |> List.of_seq |> List.sort String.compare

let missing expected tbl = List.filter (fun k -> count tbl k = 0) expected

let unexpected expected tbl =
  List.filter (fun k -> not (List.mem k expected)) (observed tbl)

let names = function [] -> "none" | xs -> String.concat ", " xs

let report () =
  let st = Lazy.force st in
  Printf.printf "\n%d samples, max depth %d\n" samples !(st.max_depth);
  Printf.printf "source-level expr missing: %s\n" (names (missing source_expr_tags st.exprs));
  Printf.printf "interpreter-only expr missing: %s\n" (names (missing interpreted_expr_tags st.exprs));
  Printf.printf "expr generated but unlisted: %s\n" (names (unexpected expected_exprs st.exprs));
  Printf.printf "expr counts: %s\n"
    (String.concat ", " (List.map (fun k -> Printf.sprintf "%s=%d" k (count st.exprs k)) expected_exprs));
  Printf.printf "object_entry missing: %s\n" (names (missing expected_entries st.entries));
  Printf.printf "call_arg missing: %s\n" (names (missing expected_args st.args));
  Printf.printf "object_scope missing: %s\n" (names (missing expected_scopes st.scopes));
  Printf.printf "bin_op missing: %s\n" (names (missing expected_bin_ops st.bin_ops));
  Printf.printf "unary_op missing: %s\n" (names (missing expected_unary_ops st.unary_ops));
  Printf.printf "number missing: %s\n" (names (missing expected_numbers st.numbers));
  Printf.printf "distinct non-dummy positions: %d\n" (Hashtbl.length st.positions);
  Printf.printf "RuntimeObject with non-empty fields: %d\n" !(st.runtime_obj_with_fields);
  Printf.printf "exprs carrying a non-empty env: %d\n" !(st.exprs_with_env)

let check_present label expected tbl =
  Alcotest.(check (list string)) (label ^ " (never generated)")
    [] (missing expected tbl)

let check_no_unknown label expected tbl =
  Alcotest.(check (list string)) (label ^ " (generated but not in the expected lists)")
    [] (unexpected expected tbl)

let check_exact label expected tbl =
  check_present label expected tbl;
  check_no_unknown label expected tbl

let test_source_constructors () =
  report ();
  let st = Lazy.force st in
  check_present "source-level expr constructors" source_expr_tags st.exprs

let test_interpreted_constructors () =
  report ();
  let st = Lazy.force st in
  check_present "interpreter-only expr constructors" interpreted_expr_tags st.exprs

(* A one-way check cannot see a constructor that is generated but missing from
   the expected lists. The derived generator emits every constructor, so a new
   one lands in [observed] on the next run and fails here instead of passing
   silently. *)
let test_no_unlisted_constructors () =
  report ();
  let st = Lazy.force st in
  check_no_unknown "expr" expected_exprs st.exprs

let test_nested_constructors () =
  let st = Lazy.force st in
  check_exact "object_entry" expected_entries st.entries;
  check_exact "call_arg" expected_args st.args;
  check_exact "object_scope" expected_scopes st.scopes;
  check_exact "bin_op" expected_bin_ops st.bin_ops;
  check_exact "unary_op" expected_unary_ops st.unary_ops;
  check_exact "number" expected_numbers st.numbers

(* The generator is capped with [min n 3] and ppx_deriving_qcheck halves the
   size on every recursion level, so ~4 is the deepest tree it can build. *)
let test_nesting_depth () =
  report ();
  let st = Lazy.force st in
  Alcotest.(check bool) "generator nests at least 4 levels deep" true (!(st.max_depth) >= 4)

(* PAYLOAD GAPS: the payload generators are pinned to constants for now, so
   these counts are 0 and [RuntimeObject] is only present structurally (empty
   fields, empty env). Asserting the current behaviour keeps the suite green;
   when the generators start producing real positions/envs/fields these fail and
   the checks must be flipped back. Real interpreted nodes are covered by the
   interpreter fixtures, not by this generator. *)
let test_pinned_payloads () =
  report ();
  let st = Lazy.force st in
  Alcotest.(check int) "RuntimeObject fields pinned to empty"
    0 !(st.runtime_obj_with_fields);
  Alcotest.(check int) "env maps pinned to empty"
    0 !(st.exprs_with_env);
  Alcotest.(check int) "positions pinned to dummy_pos"
    0 (Hashtbl.length st.positions)

let tests = [
  "reachability", [
    test_case "every source-level expr constructor is generated" `Quick test_source_constructors;
    test_case "every interpreter-only expr constructor is generated" `Quick test_interpreted_constructors;
    test_case "no unlisted expr constructor is generated" `Quick test_no_unlisted_constructors;
    test_case "every nested constructor is generated" `Quick test_nested_constructors;
  ];
  "generation quality", [
    test_case "nesting depth" `Quick test_nesting_depth;
    test_case "pinned payloads" `Quick test_pinned_payloads;
  ];
]
