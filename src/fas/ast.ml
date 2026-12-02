type aggregate_length = { expression : expr; text : string; span : Span.t }

and ty =
  | Bool
  | Int of int_kind
  | Float of float_kind
  | Addr
  | Handle of ty
  (* `secret[T]`: a constant-time value ("Fas v2 decisions.md", constant
     time). Sema checks it as T and enforces the secrecy rules separately *)
  | Secret of ty
  | Array of aggregate_length * ty
  | Vec of aggregate_length * ty
  | Named_type of string * Span.t
  | Applied_type of string * Span.t * generic_arg list * Span.t
  | Void

(* usize and isize are spellings of u64 and i64: one 64-bit target (removal B2) *)
and int_kind = U8 | U16 | U32 | U64 | I8 | I16 | I32 | I64
and float_kind = F32 | F64

and generic_arg =
  | Type_arg of ty
  | Type_or_index of ty
  | Const_arg of expr
  | Name_arg of string * Span.t

and expr =
  | Int_lit of string * Span.t
  | Float_lit of string * Span.t
  | Bool_lit of bool * Span.t
  | Null of Span.t
  | String_lit of bool * string * Span.t
  | Byte_string of string * Span.t
  | Ident of string * Span.t
  | Unary of unop * expr * Span.t
  | C_dereference of expr * string option * Span.t
  | C_dot_star of expr * Span.t
  | Parenthesized of expr * Span.t
  | Binary of binop * expr * expr * Span.t
  | Call of expr * expr list * Span.t
  | Generic_args of expr * generic_arg list * Span.t
  | Cast of cast_kind * ty * expr * Span.t
  | Select of expr * generic_arg list * Span.t
  | Field of expr * string * Span.t
  | Arrow_field of expr * string * Span.t * Span.t
  | Addr_of of expr * Span.t
  | Handle_from_addr of ty * expr * Span.t
  | Sizeof of ty * Span.t
  | Sizeof_value of expr * Span.t
  | Alignof of ty * Span.t
  | Offsetof of ty * string * Span.t * Span.t
  | Splat of expr * Span.t
  | Ternary of expr * expr * expr * Span.t
  | Array_lit of expr list * Span.t
  | Designated_field of string * Span.t * expr * Span.t
  | Designated_index of expr * expr * Span.t
  (* errors: `try CALL` and `CALL catch ...`; the span covers the whole form *)
  | Try of expr * Span.t
  | Catch of expr * catch_handler * Span.t

(* `catch VALUE` substitutes a value. A `catch [e] { }` block is only valid as
   the whole value of a statement: a whole expression statement, a declaration's
   value, an assignment's value or a `return` value. The parser turns those into
   [Catch_stmt]; anywhere else sema refuses it, since inside an expression the
   block would leave with operands half evaluated. *)
and catch_handler =
  | Catch_value of expr
  | Catch_block of (string * Span.t) option * stmt list

and catch_target =
  | Catch_let of { name : string; ty : ty; ty_span : Span.t }
  | Catch_assign of assign_target
  | Catch_discard
  (* `return CALL catch [e] { BODY }`: returns the call's value *)
  | Catch_return

and unop = Neg | Not | Bit_not

and binop =
  | Add
  | Sub
  | Mul
  | Div
  | Rem
  | Bit_and
  | Bit_or
  | Bit_xor
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge
  | And
  | Or
  | Shl
  | Shr

and cast_kind = Zext | Sext | Trunc | Bitcast | Float_widen

and stmt =
  | Let of {
      name : string;
      ty : ty;
      ty_span : Span.t;
      init : expr option;
      (* the variable of a range loop `for i T in a..b`: cannot be assigned *)
      readonly : bool;
      span : Span.t;
    }
  | View of { name : string; name_span : Span.t; place : expr; span : Span.t }
  | Assign of assign_target * expr * Span.t
  | Compound_assign of assign_target * binop * expr * Span.t * Span.t
  | Return of expr option * Span.t
  | If of expr * stmt list * stmt list option * Span.t
  | While of loop_label option * expr * stmt list * Span.t
  | Break of (string * Span.t) option * Span.t
  | Continue of (string * Span.t) option * Span.t
  | Defer of stmt list * Span.t
  | Expr_stmt of expr * Span.t * Span.t
  | Block of stmt list * Span.t
  | For of
      loop_label option * stmt option * expr option * stmt option * stmt list * Span.t
  | Switch of expr * (expr list * stmt list) list * stmt list option * Span.t
  | Const_for of {
      name : string;
      name_span : Span.t;
      ty : ty;
      ty_span : Span.t;
      low : expr;
      high : expr;
      body : stmt list;
      span : Span.t;
    }
  | Const_copy of {
      name : string;
      ty : ty;
      value : int64;
      note : string;
      body : stmt list;
      span : Span.t;
    }
  | Fail of expr * Span.t
  (* `const assert(cond)` / `const assert(cond, "message")` (D2): checked at
     compile time, once per specialization of a generic body *)
  | Const_assert_stmt of { cond : expr; message : string option; span : Span.t }
  | Errdefer of (string * Span.t) option * stmt list * Span.t
  (* `[x T =] CALL catch [e] { BODY }` and `x = CALL catch [e] { BODY }` *)
  | Catch_stmt of {
      target : catch_target;
      call : expr;
      binding : (string * Span.t) option;
      body : stmt list;
      span : Span.t;
    }

and loop_label = { name : string; span : Span.t }

and assign_target =
  | Target_ident of string * Span.t
  | Target_select of expr * generic_arg list
  | Target_field of expr * string * Span.t

and field = {
  name : string;
  ty : ty;
  ty_span : Span.t;
  span : Span.t;
  offset : int option;
  unsupported_reason : string option;
}

and param = { name : string; ty : ty; ty_span : Span.t; span : Span.t }
and const_param = { name : string; ty : ty; ty_span : Span.t; span : Span.t }

(* `LESS fn(T, T) bool`: a function generic parameter (D1). Its argument is
   a function named at the call site; Sema_fn_generics removes these before
   any other pass sees the program. *)
and fn_param = {
  name : string;
  params : ty list;
  ret : ty;
  fails : bool;
  span : Span.t;
}

and generic_param =
  | Type_param of { name : string; span : Span.t }
  | Const_param of const_param
  | Fn_param of fn_param

and body = Declaration | Statements of stmt list
and linkage = Internal | External_c
and global_linkage = Internal_global | Export_c | Import_c | Import_const_c
and c_fragment = { tag : string; text : string }
and c_header = C_quoted of string | C_system of string | C_fragment of c_fragment
and pkg = { modules : string; modules_span : Span.t }

and item =
  (* [os]: `use linux "f.fas"` — only part of the program when building for
     that OS (--os). None for an unconditional use. *)
  | Use of {
      path : string;
      c_header : c_header option;
      (* `use "C" ... as NAME`: the file-local alias of the C scope *)
      alias : (string * Span.t) option;
      os : Target_layout.os option;
      span : Span.t;
    }
  | Pkg of { pkg : pkg; span : Span.t }
  (* a top-level `const assert(cond[, "message"])` (D2) *)
  | Const_assert of { cond : expr; message : string option; span : Span.t }
  | Const of {
      name : string;
      name_span : Span.t;
      ty_span : Span.t;
      ty : ty;
      value : expr;
      (* `const NAME T = const { BODY }` (D2): BODY fills NAME, a zeroed
         writable T while it runs; Sema_const_calls runs it and replaces
         [value] with the result before any other check. Sema refuses a
         constant whose fill is still here. *)
      fill : stmt list option;
      span : Span.t;
      extent : Span.t;
    }
  | Global of {
      name : string;
      name_span : Span.t;
      ty_span : Span.t;
      ty : ty;
      init : expr option;
      linkage : global_linkage;
      thread_local : bool;
      span : Span.t;
      extent : Span.t;
    }
  | Struct of {
      name : string;
      name_span : Span.t;
      generic_params : generic_param list;
      fields : field list;
      align : int option;
      size : int option;
      is_union : bool;
      (* `value struct`: passed, returned and assigned by value *)
      is_value : bool;
      span : Span.t;
      extent : Span.t;
    }
  | Opaque of { name : string; name_span : Span.t; span : Span.t; extent : Span.t }
  | Type_alias of {
      name : string;
      name_span : Span.t;
      ty : ty;
      ty_span : Span.t;
      span : Span.t;
      extent : Span.t;
    }
  (* `enum Name K { A  B = 5 }`: each member with its span and optional
     value (an integer literal) *)
  | Enum of {
      name : string;
      name_span : Span.t;
      repr : ty;
      repr_span : Span.t;
      members : (string * Span.t * expr option) list;
      span : Span.t;
      extent : Span.t;
    }
  (* `error A, B = 2`: each name with its span and an optional pinned code *)
  | Error_decl of {
      names : (string * Span.t * expr option) list;
      span : Span.t;
      extent : Span.t;
    }
  | Func of {
      name : string;
      name_span : Span.t;
      ret_span : Span.t;
      params : param list;
      ret : ty;
      fails : bool;
      body : body;
      linkage : linkage;
      variadic : bool;
      generic_params : generic_param list;
      span : Span.t;
      extent : Span.t;
      body_span : Span.t;
    }

type program = { items : item list }

let const_item name name_span ty value span =
  Const
    { name; name_span; ty_span = name_span; ty; value; fill = None; span; extent = span }

let with_extent extent = function
  | Const c -> Const { c with extent }
  | Global g -> Global { g with extent }
  | Struct s -> Struct { s with extent }
  | Opaque o -> Opaque { o with extent }
  | Type_alias t -> Type_alias { t with extent }
  | Error_decl e -> Error_decl { e with extent }
  | Enum e -> Enum { e with extent }
  | Func f -> Func { f with extent }
  | (Use _ | Pkg _ | Const_assert _) as item -> item

let stored_expr_span = function
  | Int_lit (_, s)
  | Float_lit (_, s)
  | Bool_lit (_, s)
  | Null s
  | String_lit (_, _, s)
  | Byte_string (_, s)
  | Ident (_, s)
  | Call (_, _, s)
  | Generic_args (_, _, s)
  | Cast (_, _, _, s)
  | Select (_, _, s)
  | Addr_of (_, s)
  | Handle_from_addr (_, _, s)
  | Sizeof (_, s)
  | Sizeof_value (_, s)
  | Alignof (_, s)
  | Offsetof (_, _, _, s)
  | Splat (_, s)
  | Ternary (_, _, _, s)
  | Array_lit (_, s)
  | Designated_field (_, _, _, s)
  | Designated_index (_, _, s)
  | Try (_, s)
  | Catch (_, _, s) ->
      s
  | C_dereference (_, _, s) | C_dot_star (_, s) -> s
  | Unary _ | Binary _ | Parenthesized _ | Arrow_field _ | Field _ -> assert false

let rec expr_span = function
  | Binary (_, left, right, _) ->
      let left_span = expr_start_span left and right_span = expr_end_span right in
      Span.make ~file:left_span.Span.file ~start_offset:left_span.Span.start_offset
        ~end_offset:right_span.Span.end_offset ~line:left_span.Span.line
        ~column:left_span.Span.column
  | Unary (_, operand, operator_span) ->
      let end_span = expr_end_span operand in
      Span.make ~file:operator_span.Span.file
        ~start_offset:operator_span.Span.start_offset
        ~end_offset:end_span.Span.end_offset ~line:operator_span.Span.line
        ~column:operator_span.Span.column
  | Parenthesized (_, span) -> span
  | Arrow_field (base, _, _, field_span) | Field (base, _, field_span) ->
      let base_span = expr_start_span base in
      Span.make ~file:base_span.Span.file ~start_offset:base_span.Span.start_offset
        ~end_offset:field_span.Span.end_offset ~line:base_span.Span.line
        ~column:base_span.Span.column
  | expression -> stored_expr_span expression

(* The start of a binary or field expression is that of its leftmost
   operand, and the end of a binary that of its rightmost: a walk down the
   spine. Diagnostics and checks ask for the span of every node of a long
   chain (`1 + 1 + ... + 1`, `a.b.c...`), so each walk is memoized by the
   node's own span, checked against the operand it walked (physically), so
   that a rewritten tree misses the cache rather than reading a stale span.
   Without this a chain of n operators takes O(n^2). *)
and start_memo : (Span.t, expr * Span.t) Hashtbl.t = Hashtbl.create 64
and end_memo : (Span.t, expr * Span.t) Hashtbl.t = Hashtbl.create 64

and memo_span table key operand walk =
  match Hashtbl.find_opt table key with
  | Some (cached, span) when cached == operand -> span
  | _ ->
      let span = walk operand in
      Hashtbl.replace table key (operand, span);
      span

and expr_start_span = function
  | Binary (_, left, _, s) -> memo_span start_memo s left expr_start_span
  | Parenthesized (_, span) -> span
  | Arrow_field (base, _, _, s) | Field (base, _, s) -> memo_span start_memo s base expr_start_span
  | expression -> expr_span expression

and expr_end_span = function
  | Binary (_, _, right, s) -> memo_span end_memo s right expr_end_span
  | Parenthesized (_, span) -> span
  | Arrow_field (_, _, _, field_span) | Field (_, _, field_span) -> field_span
  | expression -> expr_span expression

let rec expr_leading_operator = function
  | Binary (_, left, _, _) | Ternary (left, _, _, _) -> expr_leading_operator left
  | Unary (Neg, _, _) -> Some "-"
  | Addr_of _ -> Some "&"
  | _ -> None

let rec index_expression = function
  | Named_type (name, span) -> Ident (name, span)
  | Applied_type (name, _, arguments, span) ->
      Select (Ident (name, span), List.map index_argument arguments, span)
  | _ -> failwith "internal error: ambiguous index requires a named type application"

and index_argument = function
  | Type_or_index ty -> Const_arg (index_expression ty)
  | argument -> argument

let stmt_span = function
  | Let { span; _ }
  | View { span; _ }
  | Assign (_, _, span)
  | Compound_assign (_, _, _, span, _)
  | Return (_, span)
  | If (_, _, _, span)
  | While (_, _, _, span)
  | Break (_, span)
  | Continue (_, span)
  | Defer (_, span)
  | Expr_stmt (_, span, _)
  | Block (_, span)
  | For (_, _, _, _, _, span)
  | Switch (_, _, _, span)
  | Const_for { span; _ }
  | Const_copy { span; _ }
  | Fail (_, span)
  | Errdefer (_, _, span)
  | Const_assert_stmt { span; _ }
  | Catch_stmt { span; _ } ->
      span

let string_literal_name c value =
  let buffer = Buffer.create (String.length value) in
  let escape = function
    | '\000' -> "\\0"
    | '\n' -> "\\n"
    | '\r' -> "\\r"
    | '\t' -> "\\t"
    | '\\' -> "\\\\"
    | '"' -> "\\\""
    | character when Char.code character < 32 || Char.code character > 126 ->
        Printf.sprintf "\\x%02x" (Char.code character)
    | character -> String.make 1 character
  in
  String.iter (fun character -> Buffer.add_string buffer (escape character)) value;
  (if c then "c" else "") ^ "\"" ^ Buffer.contents buffer ^ "\""

let rec type_name = function
  | Bool -> "bool"
  | Int U8 -> "u8"
  | Int U16 -> "u16"
  | Int U32 -> "u32"
  | Int U64 -> "u64"
  | Int I8 -> "i8"
  | Int I16 -> "i16"
  | Int I32 -> "i32"
  | Int I64 -> "i64"
  | Float F32 -> "f32"
  | Float F64 -> "f64"
  | Addr -> "addr"
  | Handle t -> "handle[" ^ type_name t ^ "]"
  | Secret t -> "secret[" ^ type_name t ^ "]"
  | Array (n, t) -> "arr[" ^ n.text ^ ", " ^ type_name t ^ "]"
  | Vec (n, t) -> "vec[" ^ n.text ^ ", " ^ type_name t ^ "]"
  | Named_type (s, _) -> s
  | Applied_type (name, _, args, _) ->
      name ^ "[" ^ String.concat ", " (List.map generic_arg_name args) ^ "]"
  | Void -> "void"

(* `fn(T, T) bool fails`: the written type of a function generic parameter *)
and fn_param_type_name (f : fn_param) =
  "fn(" ^ String.concat ", " (List.map type_name f.params) ^ ")"
  ^ (if f.ret = Void then "" else " " ^ type_name f.ret)
  ^ if f.fails then " fails" else ""

and generic_arg_name = function
  | Type_arg t | Type_or_index t -> type_name t
  | Const_arg e -> expr_name e
  | Name_arg (name, _) -> name

and binop_precedence = function
  | Or -> 1
  | And -> 2
  | Bit_or -> 3
  | Bit_xor -> 4
  | Bit_and -> 5
  | Eq | Ne -> 6
  | Lt | Le | Gt | Ge -> 7
  | Shl | Shr -> 8
  | Add | Sub -> 9
  | Mul | Div | Rem -> 10

and expr_precedence = function
  | Ternary _ -> 0
  | Binary (op, _, _, _) -> binop_precedence op
  | Unary _ | C_dereference _ | Addr_of _ | Sizeof_value _ -> 11
  | Call _ | Generic_args _ | Cast _ | Select _ | C_dot_star _ | Field _ | Arrow_field _
    ->
      12
  | _ -> 13

(* the source text of an expression, written into one buffer: building it
   with `^` copies a left-deep chain's prefix at every level, quadratic in
   its length (a 100k-term `a + 1 + ... + 1` took minutes to name in an
   error message, a fas_refuse find) *)
and expr_name expression =
  let buffer = Buffer.create 64 in
  add_expr_name buffer expression;
  Buffer.contents buffer

and add_expr_name_child buffer parent_precedence right_child expression =
  let precedence = expr_precedence expression in
  if precedence < parent_precedence || (precedence = parent_precedence && right_child)
  then (
    Buffer.add_char buffer '(';
    add_expr_name buffer expression;
    Buffer.add_char buffer ')')
  else add_expr_name buffer expression

and add_expr_name buffer expression =
  let add = Buffer.add_string buffer in
  let name = add_expr_name buffer in
  let child = add_expr_name_child buffer in
  let list separator add_one items =
    List.iteri
      (fun index item ->
        if index > 0 then add separator;
        add_one item)
      items
  in
  match expression with
  | Int_lit (s, _) -> add s
  | Float_lit (s, _) -> add s
  | Bool_lit (true, _) -> add "true"
  | Bool_lit (false, _) -> add "false"
  | Null _ -> add "null"
  | String_lit (c, s, _) -> add (string_literal_name c s)
  | Byte_string (s, _) -> add ("b" ^ string_literal_name false s)
  | Ident (s, _) -> add s
  | Unary (op, e, _) ->
      add (match op with Neg -> "-" | Not -> "!" | Bit_not -> "~");
      (match (op, e) with
      | Neg, Unary (Neg, _, _) | Not, Unary (Not, _, _) | Bit_not, Unary (Bit_not, _, _)
        ->
          add " "
      | _ -> ());
      child 11 false e
  | C_dereference (e, _, _) ->
      add "*";
      child 11 false e
  | C_dot_star (e, _) ->
      child 12 false e;
      add ".*"
  | Parenthesized (e, _) ->
      add "(";
      name e;
      add ")"
  | Binary (op, l, r, _) ->
      child (binop_precedence op) false l;
      add " ";
      add
        (match op with
        | Add -> "+"
        | Sub -> "-"
        | Mul -> "*"
        | Div -> "/"
        | Rem -> "%"
        | Bit_and -> "&"
        | Bit_or -> "|"
        | Bit_xor -> "^"
        | Eq -> "=="
        | Ne -> "!="
        | Lt -> "<"
        | Le -> "<="
        | Gt -> ">"
        | Ge -> ">="
        | And -> "&&"
        | Or -> "||"
        | Shl -> "<<"
        | Shr -> ">>");
      add " ";
      child (binop_precedence op) true r
  | Call (f, xs, _) ->
      child 12 false f;
      add "(";
      list ", " name xs;
      add ")"
  | Generic_args (f, xs, _) ->
      child 12 false f;
      add "[";
      list ", " (fun x -> add (generic_arg_name x)) xs;
      add "]"
  | Cast (k, t, e, _) ->
      add
        (match k with
        | Zext -> "zext"
        | Sext -> "sext"
        | Trunc -> "trunc"
        | Bitcast -> "bitcast"
        | Float_widen -> "fpext");
      add "[";
      add (type_name t);
      add "](";
      name e;
      add ")"
  | Select (a, args, _) ->
      child 12 false a;
      add "[";
      list ", " (fun x -> add (generic_arg_name x)) args;
      add "]"
  | Field (a, n, _) ->
      child 12 false a;
      add ".";
      add n
  | Arrow_field (a, n, _, _) ->
      child 12 false a;
      add "->";
      add n
  | Addr_of ((Addr_of _ as e), _) ->
      add "&(";
      name e;
      add ")"
  | Addr_of (e, _) ->
      add "&";
      child 11 false e
  | Handle_from_addr (t, e, _) ->
      add "handle_from_addr[";
      add (type_name t);
      add "](";
      name e;
      add ")"
  | Sizeof (t, _) ->
      add "sizeof[";
      add (type_name t);
      add "]"
  | Sizeof_value (e, _) ->
      add "sizeof ";
      child 11 false e
  | Alignof (t, _) ->
      add "alignof[";
      add (type_name t);
      add "]"
  | Offsetof (t, f, _, _) ->
      add "offsetof[";
      add (type_name t);
      add ", ";
      add f;
      add "]"
  | Splat (e, _) ->
      add "splat(";
      name e;
      add ")"
  | Ternary (c, a, b, _) ->
      add "if ";
      name c;
      add " { ";
      name a;
      add " } else { ";
      name b;
      add " }"
  | Array_lit (xs, _) ->
      add "{";
      list ", " name xs;
      add "}"
  | Designated_field (field, _, value, _) ->
      add ".";
      add field;
      add " = ";
      name value
  | Designated_index (index, value, _) ->
      add "[";
      name index;
      add "] = ";
      name value
  | Try (call, _) ->
      add "try ";
      name call
  | Catch (call, Catch_value value, _) ->
      name call;
      add " catch ";
      name value
  | Catch (call, Catch_block (binding, _), _) ->
      name call;
      add " catch ";
      Option.iter
        (fun (binding, _) ->
          add binding;
          add " ")
        binding;
      add "{ ... }"

let aggregate_length expression span = { expression; text = expr_name expression; span }

let int_aggregate_length length span =
  aggregate_length (Int_lit (string_of_int length, span)) span

let item_span = function
  | Use { span; _ }
  | Pkg { span; _ }
  | Const_assert { span; _ }
  | Const { span; _ }
  | Global { span; _ }
  | Struct { span; _ }
  | Opaque { span; _ }
  | Type_alias { span; _ }
  | Error_decl { span; _ }
  | Enum { span; _ }
  | Func { span; _ } ->
      span

let render_program program =
  let buffer = Buffer.create 4096 in
  let text = Buffer.add_string buffer in
  let add_name = text in
  let add_escaped s =
    let length = String.length s in
    let rec go i =
      if i < length then (
        let stop = min length (i + 256) in
        text (String.escaped (String.sub s i (stop - i)));
        go stop)
    in
    go 0
  in
  let emit_comma_list : 'a. ('a -> unit) -> 'a list -> unit =
   fun emit xs ->
    List.iteri
      (fun i x ->
        if i > 0 then text ", ";
        emit x)
      xs
  in
  let rec emit_ty ty =
    match ty with
    | Bool -> text "bool"
    | Int U8 -> text "u8"
    | Int U16 -> text "u16"
    | Int U32 -> text "u32"
    | Int U64 -> text "u64"
    | Int I8 -> text "i8"
    | Int I16 -> text "i16"
    | Int I32 -> text "i32"
    | Int I64 -> text "i64"
    | Float F32 -> text "f32"
    | Float F64 -> text "f64"
    | Addr -> text "addr"
    | Handle inner ->
        text "handle[";
        emit_ty inner;
        text "]"
    | Secret inner ->
        text "secret[";
        emit_ty inner;
        text "]"
    | Array (n, inner) ->
        text "arr[";
        add_name n.text;
        text ", ";
        emit_ty inner;
        text "]"
    | Vec (n, inner) ->
        text "vec[";
        add_name n.text;
        text ", ";
        emit_ty inner;
        text "]"
    | Named_type (name, _) -> add_name name
    | Applied_type (name, _, args, _) ->
        add_name name;
        text "[";
        emit_comma_list emit_generic_arg args;
        text "]"
    | Void -> text "void"
  and emit_generic_arg = function
    | Type_arg ty | Type_or_index ty -> emit_ty ty
    | Const_arg e -> emit_expr e
    | Name_arg (name, _) -> add_name name
  and emit_generic_param = function
    | Type_param { name; _ } -> add_name name
    | Const_param { name; ty; _ } ->
        add_name name;
        text " const ";
        emit_ty ty
    | Fn_param { name; params; ret; fails; _ } ->
        add_name name;
        text " fn(";
        emit_comma_list emit_ty params;
        text ")";
        if ret <> Void then (
          text " ";
          emit_ty ret);
        if fails then text " fails"
  and emit_generic_params = function
    | [] -> ()
    | params ->
        text "[";
        emit_comma_list emit_generic_param params;
        text "]"
  and emit_expr e =
    match e with
    | Int_lit (s, _) -> add_name s
    | Float_lit (s, _) -> add_name s
    | Bool_lit (true, _) -> text "true"
    | Bool_lit (false, _) -> text "false"
    | Null _ -> text "null"
    | String_lit (c, s, _) ->
        text (if c then "c\"" else "\"");
        add_escaped s;
        text "\""
    | Byte_string (s, _) ->
        text "b\"";
        add_escaped s;
        text "\""
    | Ident (name, _) -> add_name name
    | Unary (op, x, _) ->
        text (match op with Neg -> "-" | Not -> "!" | Bit_not -> "~");
        emit_expr x
    | C_dereference (x, _, _) ->
        text "*";
        emit_expr x
    | C_dot_star (x, _) ->
        emit_expr x;
        text ".*"
    | Parenthesized (x, _) ->
        text "(";
        emit_expr x;
        text ")"
    | Binary (op, l, r, _) ->
        emit_expr l;
        text " ";
        text
          (match op with
          | Add -> "+"
          | Sub -> "-"
          | Mul -> "*"
          | Div -> "/"
          | Rem -> "%"
          | Bit_and -> "&"
          | Bit_or -> "|"
          | Bit_xor -> "^"
          | Eq -> "=="
          | Ne -> "!="
          | Lt -> "<"
          | Le -> "<="
          | Gt -> ">"
          | Ge -> ">="
          | And -> "&&"
          | Or -> "||"
          | Shl -> "<<"
          | Shr -> ">>");
        text " ";
        emit_expr r
    | Call (f, xs, _) ->
        emit_expr f;
        text "(";
        emit_comma_list emit_expr xs;
        text ")"
    | Generic_args (f, xs, _) ->
        emit_expr f;
        text "[";
        emit_comma_list emit_generic_arg xs;
        text "]"
    | Cast (k, ty, x, _) ->
        text
          (match k with
          | Zext -> "zext["
          | Sext -> "sext["
          | Trunc -> "trunc["
          | Bitcast -> "bitcast["
          | Float_widen -> "fpext[");
        emit_ty ty;
        text "](";
        emit_expr x;
        text ")"
    | Select (a, args, _) ->
        emit_expr a;
        text "[";
        List.iteri
          (fun i arg ->
            if i > 0 then text ", ";
            match arg with
            | Type_arg ty | Type_or_index ty -> emit_ty ty
            | Const_arg e -> emit_expr e
            | Name_arg (name, _) -> add_name name)
          args;
        text "]"
    | Field (a, name, _) ->
        emit_expr a;
        text ".";
        add_name name
    | Arrow_field (a, name, _, _) ->
        emit_expr a;
        text "->";
        add_name name
    | Addr_of (x, _) ->
        text "&";
        emit_expr x
    | Handle_from_addr (t, x, _) ->
        text "handle_from_addr[";
        emit_ty t;
        text "]( ";
        emit_expr x;
        text ")"
    | Sizeof (ty, _) ->
        text "sizeof[";
        emit_ty ty;
        text "]"
    | Sizeof_value (e, _) ->
        text "sizeof ";
        emit_expr e
    | Alignof (ty, _) ->
        text "alignof[";
        emit_ty ty;
        text "]"
    | Offsetof (ty, name, _, _) ->
        text "offsetof[";
        emit_ty ty;
        text ", ";
        add_name name;
        text "]"
    | Splat (x, _) ->
        text "splat(";
        emit_expr x;
        text ")"
    | Ternary (c, a, b, _) ->
        emit_expr c;
        text " ? ";
        emit_expr a;
        text " : ";
        emit_expr b
    | Array_lit (xs, _) ->
        text "{";
        emit_comma_list emit_expr xs;
        text "}"
    | Designated_field (name, _, value, _) ->
        text ".";
        add_name name;
        text " = ";
        emit_expr value
    | Designated_index (index, value, _) ->
        text "[";
        emit_expr index;
        text "] = ";
        emit_expr value
    | Try (call, _) ->
        text "try ";
        emit_expr call
    | Catch (call, Catch_value value, _) ->
        emit_expr call;
        text " catch ";
        emit_expr value
    | Catch (call, Catch_block (binding, _), _) ->
        emit_expr call;
        text " catch ";
        Option.iter
          (fun (name, _) ->
            add_name name;
            text " ")
          binding;
        text "{ ... }"
  and emit_stmt indent s =
    match s with
    | Let { name; ty; init; _ } -> (
        text indent;
        add_name name;
        text " ";
        emit_ty ty;
        match init with
        | None -> ()
        | Some e ->
            text " = ";
            emit_expr e)
    | View { name; place; _ } ->
        text indent;
        text "view ";
        add_name name;
        text " = ";
        emit_expr place
    | Assign (Target_ident (name, _), e, _) ->
        text indent;
        add_name name;
        text " = ";
        emit_expr e
    | Assign (_, e, _) ->
        text indent;
        text "<target> = ";
        emit_expr e
    | Compound_assign (_, _, e, _, _) ->
        text indent;
        text "<target> compound= ";
        emit_expr e
    | Return (None, _) ->
        text indent;
        text "return"
    | Return (Some e, _) ->
        text indent;
        text "return ";
        emit_expr e
    | Expr_stmt (e, _, _) ->
        text indent;
        emit_expr e
    | Break (None, _) ->
        text indent;
        text "break"
    | Break (Some (name, _), _) ->
        text indent;
        text "break ";
        add_name name
    | Continue (None, _) ->
        text indent;
        text "continue"
    | Continue (Some (name, _), _) ->
        text indent;
        text "continue ";
        add_name name
    | Defer (xs, _) ->
        text indent;
        text "defer {";
        emit_lines (indent ^ "  ") xs;
        text "\n";
        text indent;
        text "}"
    | Block (xs, _) | Const_copy { body = xs; _ } ->
        text indent;
        text "{";
        emit_lines (indent ^ "  ") xs;
        text "\n";
        text indent;
        text "}"
    | Const_for { name; ty; low; high; body; _ } ->
        text indent;
        text "for const ";
        add_name name;
        text " ";
        emit_ty ty;
        text " in ";
        emit_expr low;
        text "..";
        emit_expr high;
        text " {";
        emit_lines (indent ^ "  ") body;
        text "\n";
        text indent;
        text "}"
    | If (c, yes, no, _) -> (
        text indent;
        text "if ";
        emit_expr c;
        text " {";
        emit_lines (indent ^ "  ") yes;
        text "\n";
        text indent;
        text "}";
        match no with
        | None -> ()
        | Some xs ->
            text "\n";
            text indent;
            text "else {";
            emit_lines (indent ^ "  ") xs;
            text "\n";
            text indent;
            text "}")
    | While (label, c, xs, _) ->
        text indent;
        Option.iter
          (fun label ->
            add_name label.name;
            text ": ")
          label;
        text "while ";
        emit_expr c;
        text " {";
        emit_lines (indent ^ "  ") xs;
        text "\n";
        text indent;
        text "}"
    | For (label, _, _, _, xs, _) ->
        text indent;
        Option.iter
          (fun label ->
            add_name label.name;
            text ": ")
          label;
        text "for ... {";
        emit_lines (indent ^ "  ") xs;
        text "\n";
        text indent;
        text "}"
    | Switch (e, _, _, _) ->
        text indent;
        text "switch ";
        emit_expr e;
        text " { ... }"
    | Fail (e, _) ->
        text indent;
        text "fail ";
        emit_expr e
    | Const_assert_stmt { cond; message; _ } ->
        text indent;
        emit_const_assert cond message
    | Errdefer (binding, xs, _) ->
        text indent;
        text "errdefer ";
        Option.iter
          (fun (name, _) ->
            add_name name;
            text " ")
          binding;
        text "{";
        emit_lines (indent ^ "  ") xs;
        text "\n";
        text indent;
        text "}"
    | Catch_stmt { target; call; binding; body; _ } ->
        text indent;
        (match target with
        | Catch_let { name; ty; _ } ->
            add_name name;
            text " ";
            emit_ty ty;
            text " = "
        | Catch_assign (Target_ident (name, _)) ->
            add_name name;
            text " = "
        | Catch_assign _ -> text "<target> = "
        | Catch_discard -> ()
        | Catch_return -> text "return ");
        emit_expr call;
        text " catch ";
        Option.iter
          (fun (name, _) ->
            add_name name;
            text " ")
          binding;
        text "{";
        emit_lines (indent ^ "  ") body;
        text "\n";
        text indent;
        text "}"
  and emit_const_assert cond message =
    text "const assert(";
    emit_expr cond;
    Option.iter
      (fun m ->
        text ", \"";
        add_escaped m;
        text "\"")
      message;
    text ")"
  and emit_lines indent xs =
    List.iter
      (fun s ->
        text "\n";
        emit_stmt indent s)
      xs
  and emit_body body =
    match body with
    | Declaration -> ()
    | Statements xs ->
        text " {\n";
        List.iteri
          (fun i s ->
            if i > 0 then text "\n";
            emit_stmt "  " s)
          xs;
        text "\n}"
  in
  let emit_item item =
    match item with
    | Pkg { pkg = { modules; _ }; _ } ->
        text "use pkg \"";
        add_escaped modules;
        text "\""
    | Use { path; c_header; alias; os; _ } -> (
        let as_alias () =
          Option.iter (fun (name, _) -> text (" as " ^ name)) alias
        in
        match c_header with
        | None ->
            text "use ";
            (match os with
            | Some os -> text (Target_layout.os_name os ^ " ")
            | None -> ());
            text "\"";
            add_escaped path;
            text "\"";
            as_alias ()
        | Some (C_quoted header) ->
            text ("use \"" ^ path ^ "\"");
            text " \"";
            add_escaped header;
            text "\"";
            as_alias ()
        | Some (C_system header) ->
            text ("use \"" ^ path ^ "\"");
            text " <";
            text header;
            text ">";
            as_alias ()
        | Some (C_fragment fragment) ->
            text ("use \"" ^ path ^ "\"");
            as_alias ();
            text
              (Printf.sprintf " <<%s\n%s\n%s" fragment.tag fragment.text fragment.tag))
    | Const_assert { cond; message; _ } -> emit_const_assert cond message
    | Type_alias { name; ty; _ } ->
        text "type ";
        add_name name;
        text " = ";
        emit_ty ty
    | Const { name; ty; value; fill; _ } -> (
        text "const ";
        add_name name;
        text " ";
        emit_ty ty;
        text " = ";
        match fill with
        | Some xs ->
            text "const";
            emit_body (Statements xs)
        | None -> emit_expr value)
    | Global { name; ty; init; linkage; thread_local; _ } ->
        (match linkage with
        | Internal_global -> text (if thread_local then "thread var " else "var ")
        | Export_c | Import_c | Import_const_c ->
            text (if thread_local then "extern thread var " else "extern var "));
        add_name name;
        text " ";
        emit_ty ty;
        Option.iter
          (fun value ->
            text " = ";
            emit_expr value)
          init
    | Struct { name; generic_params; fields; align; _ } ->
        text "struct ";
        add_name name;
        emit_generic_params generic_params;
        (match align with
        | None -> ()
        | Some n ->
            text " @align(";
            text (string_of_int n);
            text ")");
        text " {\n";
        List.iteri
          (fun i (f : field) ->
            if i > 0 then text "\n";
            text "  ";
            add_name f.name;
            text " ";
            emit_ty f.ty)
          fields;
        text "\n}"
    | Opaque { name; _ } ->
        (* only C import makes this item (an incomplete C type); Fas has no
           syntax for it, so it renders as a comment *)
        text "// incomplete C type ";
        add_name name
    | Error_decl { names; _ } ->
        text "error ";
        emit_comma_list
          (fun (name, _, pinned) ->
            add_name name;
            Option.iter
              (fun value ->
                text " = ";
                emit_expr value)
              pinned)
          names
    | Enum { name; repr; members; _ } ->
        text "enum ";
        add_name name;
        text " ";
        emit_ty repr;
        text " {\n";
        List.iteri
          (fun i (member, _, value) ->
            if i > 0 then text "\n";
            text "  ";
            add_name member;
            Option.iter
              (fun value ->
                text " = ";
                emit_expr value)
              value)
          members;
        text "\n}"
    | Func { name; generic_params; params; ret; fails; body; linkage; _ } ->
        text (match linkage with Internal -> "fn " | External_c -> "extern fn ");
        add_name name;
        emit_generic_params generic_params;
        text "(";
        emit_comma_list
          (fun (p : param) ->
            add_name p.name;
            text " ";
            emit_ty p.ty)
          params;
        text ") ";
        emit_ty ret;
        if fails then text " fails";
        emit_body body
  in
  List.iteri
    (fun i item ->
      if i > 0 then (
        text "\n";
        text "\n");
      emit_item item)
    program.items;
  text "\n";
  Buffer.contents buffer

let expanded_walker ~identifiers ~limit =
  let total = ref 0 in
  let failed = ref None in
  let count span =
    if !failed = None then if !total >= limit then failed := Some span else incr total
  in
  let rec go_ty at ty =
    if !failed = None then
      match ty with
      | Bool | Int _ | Float _ | Void | Addr -> count at
      | Named_type (name, _) ->
          identifiers := name :: !identifiers;
          count at
      | Handle inner | Secret inner ->
          count at;
          go_ty at inner
      | Array (length, inner) | Vec (length, inner) ->
          count at;
          go_expr length.expression;
          go_ty at inner
      | Applied_type (_, _, args, span) ->
          count span;
          List.iter (go_generic_arg span) args
  and go_generic_arg at = function
    | Type_arg inner | Type_or_index inner ->
        count at;
        go_ty at inner
    | Const_arg e ->
        count at;
        go_expr e
    | Name_arg (name, span) ->
        identifiers := name :: !identifiers;
        count span
  and go_expr e =
    if !failed = None then (
      let at = expr_span e in
      count at;
      match e with
      | Ident (name, _) -> identifiers := name :: !identifiers
      | Int_lit _ | Float_lit _ | Bool_lit _ | Null _ | String_lit _ | Byte_string _ -> ()
      | Unary (_, x, _) | C_dereference (x, _, _) | C_dot_star (x, _) -> go_expr x
      | Parenthesized (x, _) -> go_expr x
      | Binary (_, l, r, _) ->
          go_expr l;
          go_expr r
      | Call (f, xs, _) ->
          go_expr f;
          List.iter go_expr xs
      | Generic_args (f, args, _) ->
          go_expr f;
          List.iter (go_generic_arg at) args
      | Cast (_, ty, x, _) ->
          go_ty at ty;
          go_expr x
      | Select (a, args, _) ->
          go_expr a;
          List.iter (go_generic_arg at) args
      | Field (a, _, _) | Arrow_field (a, _, _, _) -> go_expr a
      | Addr_of (x, _) -> go_expr x
      | Handle_from_addr (t, x, _) ->
          go_ty at t;
          go_expr x
      | Sizeof (ty, _) | Alignof (ty, _) -> go_ty at ty
      | Sizeof_value (expression, _) -> go_expr expression
      | Offsetof (ty, _, _, _) -> go_ty at ty
      | Splat (x, _) -> go_expr x
      | Ternary (c, a, b, _) ->
          go_expr c;
          go_expr a;
          go_expr b
      | Array_lit (xs, _) -> List.iter go_expr xs
      | Designated_field (_, _, value, _) -> go_expr value
      | Designated_index (index, value, _) ->
          go_expr index;
          go_expr value
      | Try (call, _) | Catch (call, Catch_block (_, []), _) -> go_expr call
      | Catch (call, Catch_value value, _) ->
          go_expr call;
          go_expr value
      | Catch (call, Catch_block (_, body), _) ->
          go_expr call;
          go_stmts body)
  and go_target = function
    | Target_ident (name, span) ->
        identifiers := name :: !identifiers;
        count span
    | Target_select (a, args) ->
        let at = expr_span a in
        count at;
        go_expr a;
        List.iter (go_generic_arg at) args
    | Target_field (a, _, span) ->
        count span;
        go_expr a
  and go_stmts xs = List.iter go_stmt xs
  and go_stmt s =
    if !failed = None then (
      count (stmt_span s);
      match s with
      | Let { ty; init; span; _ } ->
          go_ty span ty;
          Option.iter go_expr init
      | View { place; _ } -> go_expr place
      | Assign (t, e, _) | Compound_assign (t, _, e, _, _) ->
          go_target t;
          go_expr e
      | Return (e, _) -> Option.iter go_expr e
      | If (c, yes, no, _) ->
          go_expr c;
          go_stmts yes;
          Option.iter go_stmts no
      | While (_, c, xs, _) ->
          go_expr c;
          go_stmts xs
      | Break _ | Continue _ -> ()
      | Defer (xs, _) | Block (xs, _) | Const_copy { body = xs; _ } -> go_stmts xs
      | Const_for { ty; ty_span; low; high; body; _ } ->
          go_ty ty_span ty;
          go_expr low;
          go_expr high;
          go_stmts body
      | Expr_stmt (e, _, _) -> go_expr e
      | For (_, i, c, st, body, _) ->
          Option.iter go_stmt i;
          Option.iter go_expr c;
          Option.iter go_stmt st;
          go_stmts body
      | Switch (scr, arms, default, _) ->
          go_expr scr;
          List.iter
            (fun (es, xs) ->
              List.iter go_expr es;
              go_stmts xs)
            arms;
          Option.iter go_stmts default
      | Fail (e, _) | Const_assert_stmt { cond = e; _ } -> go_expr e
      | Errdefer (_, xs, _) -> go_stmts xs
      | Catch_stmt { target; call; body; span; _ } ->
          (match target with
          | Catch_let { ty; _ } -> go_ty span ty
          | Catch_assign t -> go_target t
          | Catch_discard | Catch_return -> ());
          go_expr call;
          go_stmts body)
  and go_field (f : field) =
    if !failed = None then (
      count f.span;
      go_ty f.span f.ty)
  and go_param (p : param) =
    if !failed = None then (
      count p.span;
      go_ty p.span p.ty)
  and go_generic_param = function
    | Type_param { span; _ } -> count span
    | Const_param { ty; span; _ } ->
        count span;
        go_ty span ty
    | Fn_param { params; ret; span; _ } ->
        count span;
        List.iter (go_ty span) (ret :: params)
  and go_item item =
    if !failed = None then (
      let at = item_span item in
      count at;
      match item with
      | Use _ | Pkg _ -> ()
      | Const_assert { cond; _ } -> go_expr cond
      | Const { ty; value; fill; span; _ } ->
          go_ty span ty;
          go_expr value;
          Option.iter go_stmts fill
      | Global { name; linkage; ty; init; span; _ } ->
          if linkage <> Internal_global then identifiers := name :: !identifiers;
          go_ty span ty;
          Option.iter go_expr init
      | Struct { generic_params; fields; _ } ->
          List.iter go_generic_param generic_params;
          List.iter go_field fields
      | Opaque _ -> ()
      | Type_alias { ty; span; _ } -> go_ty span ty
      | Error_decl { names; _ } ->
          List.iter (fun (_, _, pinned) -> Option.iter go_expr pinned) names
      | Enum { members; repr; span; _ } ->
          go_ty span repr;
          List.iter (fun (_, _, value) -> Option.iter go_expr value) members
      | Func { name; linkage; params; ret; body; generic_params; span; _ } -> (
          if linkage <> Internal then identifiers := name :: !identifiers;
          List.iter go_generic_param generic_params;
          List.iter go_param params;
          go_ty span ret;
          match body with Statements xs -> go_stmts xs | Declaration -> ()))
  in
  (go_item, go_stmt, total, failed)

let fold_expanded_nodes ?(identifiers = ref []) ~limit program =
  let go_item, _, total, failed = expanded_walker ~identifiers ~limit in
  List.iter go_item program.items;
  (!total, !failed)

let count_stmt_nodes statements =
  let _, go_stmt, total, _ = expanded_walker ~identifiers:(ref []) ~limit:max_int in
  List.iter go_stmt statements;
  !total

let stmt_names statement =
  let identifiers = ref [] in
  let _, go_stmt, _, _ = expanded_walker ~identifiers ~limit:max_int in
  go_stmt statement;
  List.sort_uniq String.compare !identifiers

let count_expanded_nodes program = fst (fold_expanded_nodes ~limit:max_int program)

let used_names program =
  let identifiers = ref [] in
  ignore (fold_expanded_nodes ~identifiers ~limit:max_int program);
  List.sort_uniq String.compare !identifiers

let unresolved_names program =
  let declaration name =
    List.exists
      (function
        | Const { name = declared; _ }
        | Struct { name = declared; _ }
        | Opaque { name = declared; _ }
        | Global { name = declared; linkage = Internal_global; _ }
        | Func { name = declared; linkage = Internal; _ } ->
            declared = name
        | _ -> false)
      program.items
  in
  used_names program |> List.filter (fun name -> not (declaration name))

let check_expanded_nodes ~limits program =
  if limits.Limits.max_ast_nodes < 0 then
    Error
      (Diag.error Span.synthetic
         (Printf.sprintf "budget max_ast_nodes must not be negative (profile %s)"
            (Limits.budget_profile_name limits)))
  else
    match fold_expanded_nodes ~limit:limits.Limits.max_ast_nodes program with
    | _, None -> Ok ()
    | _, Some span ->
        Error
          (Diag.error span
             (Printf.sprintf
                "cumulative expanded AST nodes exceed budget max_ast_nodes of %d \
                 (profile %s)"
                limits.Limits.max_ast_nodes
                (Limits.budget_profile_name limits)))

(* A rewriting walk over the AST. Each hook sees a node before its children:
   [Some x] replaces the node (its children are not visited), [None] keeps it
   and visits its children. [name] renames declared item names. Used by the C
   namespace pass (C_names). *)
type mapper = {
  on_expr : expr -> expr option;
  on_ty : ty -> ty option;
  on_arg : generic_arg -> generic_arg option;
  on_target : assign_target -> assign_target option;
  on_item_name : string -> string;
}

let identity_mapper =
  {
    on_expr = (fun _ -> None);
    on_ty = (fun _ -> None);
    on_arg = (fun _ -> None);
    on_target = (fun _ -> None);
    on_item_name = Fun.id;
  }

let rec map_ty m ty =
  match m.on_ty ty with
  | Some ty -> ty
  | None -> (
      match ty with
      | Bool | Int _ | Float _ | Addr | Void | Named_type _ -> ty
      | Handle inner -> Handle (map_ty m inner)
      | Secret inner -> Secret (map_ty m inner)
      | Array (length, inner) -> Array (map_length m length, map_ty m inner)
      | Vec (length, inner) -> Vec (map_length m length, map_ty m inner)
      | Applied_type (name, span, args, args_span) ->
          Applied_type (name, span, List.map (map_arg m) args, args_span))

and map_length m length = { length with expression = map_expr m length.expression }

and map_arg m arg =
  match m.on_arg arg with
  | Some arg -> arg
  | None -> (
      match arg with
      | Type_arg ty -> Type_arg (map_ty m ty)
      | Type_or_index ty -> Type_or_index (map_ty m ty)
      | Const_arg e -> Const_arg (map_expr m e)
      | Name_arg _ -> arg)

and map_expr m e =
  match m.on_expr e with
  | Some e -> e
  | None -> (
      let ex = map_expr m in
      match e with
      | Int_lit _ | Float_lit _ | Bool_lit _ | Null _ | String_lit _ | Byte_string _
      | Ident _ ->
          e
      | Unary (op, x, s) -> Unary (op, ex x, s)
      | C_dereference (x, n, s) -> C_dereference (ex x, n, s)
      | C_dot_star (x, s) -> C_dot_star (ex x, s)
      | Parenthesized (x, s) -> Parenthesized (ex x, s)
      | Binary (op, l, r, s) -> Binary (op, ex l, ex r, s)
      | Call (f, xs, s) -> Call (ex f, List.map ex xs, s)
      | Generic_args (f, args, s) -> Generic_args (ex f, List.map (map_arg m) args, s)
      | Cast (k, ty, x, s) -> Cast (k, map_ty m ty, ex x, s)
      | Select (a, args, s) -> Select (ex a, List.map (map_arg m) args, s)
      | Field (a, n, s) -> Field (ex a, n, s)
      | Arrow_field (a, n, s1, s2) -> Arrow_field (ex a, n, s1, s2)
      | Addr_of (x, s) -> Addr_of (ex x, s)
      | Handle_from_addr (ty, x, s) -> Handle_from_addr (map_ty m ty, ex x, s)
      | Sizeof (ty, s) -> Sizeof (map_ty m ty, s)
      | Sizeof_value (x, s) -> Sizeof_value (ex x, s)
      | Alignof (ty, s) -> Alignof (map_ty m ty, s)
      | Offsetof (ty, n, s1, s2) -> Offsetof (map_ty m ty, n, s1, s2)
      | Splat (x, s) -> Splat (ex x, s)
      | Ternary (c, a, b, s) -> Ternary (ex c, ex a, ex b, s)
      | Array_lit (xs, s) -> Array_lit (List.map ex xs, s)
      | Designated_field (n, ns, v, s) -> Designated_field (n, ns, ex v, s)
      | Designated_index (i, v, s) -> Designated_index (ex i, ex v, s)
      | Try (x, s) -> Try (ex x, s)
      | Catch (x, Catch_value v, s) -> Catch (ex x, Catch_value (ex v), s)
      | Catch (x, Catch_block (b, body), s) ->
          Catch (ex x, Catch_block (b, List.map (map_stmt m) body), s))

and map_target m target =
  match m.on_target target with
  | Some target -> target
  | None -> (
  match target with
  | Target_ident _ as t -> t
  | Target_select (a, args) -> Target_select (map_expr m a, List.map (map_arg m) args)
  | Target_field (a, n, s) -> Target_field (map_expr m a, n, s))

and map_stmt m st =
  let ex = map_expr m and sts = List.map (map_stmt m) in
  match st with
  | Let l -> Let { l with ty = map_ty m l.ty; init = Option.map ex l.init }
  | View v -> View { v with place = ex v.place }
  | Assign (t, e, s) -> Assign (map_target m t, ex e, s)
  | Compound_assign (t, op, e, s1, s2) -> Compound_assign (map_target m t, op, ex e, s1, s2)
  | Return (e, s) -> Return (Option.map ex e, s)
  | If (c, a, b, s) -> If (ex c, sts a, Option.map sts b, s)
  | While (l, c, body, s) -> While (l, ex c, sts body, s)
  | Break _ | Continue _ -> st
  | Defer (body, s) -> Defer (sts body, s)
  | Expr_stmt (e, s1, s2) -> Expr_stmt (ex e, s1, s2)
  | Block (body, s) -> Block (sts body, s)
  | For (l, i, c, step, body, s) ->
      For (l, Option.map (map_stmt m) i, Option.map ex c, Option.map (map_stmt m) step, sts body, s)
  | Switch (scr, arms, default, s) ->
      Switch
        ( ex scr,
          List.map (fun (es, body) -> (List.map ex es, sts body)) arms,
          Option.map sts default,
          s )
  | Const_for c ->
      Const_for { c with ty = map_ty m c.ty; low = ex c.low; high = ex c.high; body = sts c.body }
  | Const_copy c -> Const_copy { c with ty = map_ty m c.ty; body = sts c.body }
  | Fail (e, s) -> Fail (ex e, s)
  | Const_assert_stmt c -> Const_assert_stmt { c with cond = ex c.cond }
  | Errdefer (b, body, s) -> Errdefer (b, sts body, s)
  | Catch_stmt c ->
      let target =
        match c.target with
        | Catch_let l -> Catch_let { l with ty = map_ty m l.ty }
        | Catch_assign t -> Catch_assign (map_target m t)
        | (Catch_discard | Catch_return) as t -> t
      in
      Catch_stmt { c with target; call = ex c.call; body = sts c.body }

let map_generic_param m = function
  | Type_param _ as p -> p
  | Const_param c -> Const_param { c with ty = map_ty m c.ty }
  | Fn_param f ->
      Fn_param { f with params = List.map (map_ty m) f.params; ret = map_ty m f.ret }

let map_item m item =
  let ty = map_ty m and ex = map_expr m and nm = m.on_item_name in
  match item with
  | Use _ | Pkg _ -> item
  | Const_assert c -> Const_assert { c with cond = ex c.cond }
  | Const c ->
      Const
        {
          c with
          name = nm c.name;
          ty = ty c.ty;
          value = ex c.value;
          fill = Option.map (List.map (map_stmt m)) c.fill;
        }
  | Global g -> Global { g with name = nm g.name; ty = ty g.ty; init = Option.map ex g.init }
  | Struct s ->
      Struct
        {
          s with
          name = nm s.name;
          generic_params = List.map (map_generic_param m) s.generic_params;
          fields = List.map (fun (f : field) -> { f with ty = ty f.ty }) s.fields;
        }
  | Opaque o -> Opaque { o with name = nm o.name }
  | Type_alias t -> Type_alias { t with name = nm t.name; ty = ty t.ty }
  | Enum e ->
      Enum
        {
          e with
          name = nm e.name;
          repr = ty e.repr;
          members = List.map (fun (n, s, v) -> (n, s, Option.map ex v)) e.members;
        }
  | Error_decl e ->
      Error_decl { e with names = List.map (fun (n, s, v) -> (n, s, Option.map ex v)) e.names }
  | Func f ->
      Func
        {
          f with
          name = nm f.name;
          params = List.map (fun (p : param) -> { p with ty = ty p.ty }) f.params;
          ret = ty f.ret;
          generic_params = List.map (map_generic_param m) f.generic_params;
          body =
            (match f.body with
            | Declaration -> Declaration
            | Statements body -> Statements (List.map (map_stmt m) body));
        }

let specialization_name_delimiter = "$spec$"

let specialization_template_name name =
  let delimiter_length = String.length specialization_name_delimiter in
  let limit = String.length name - delimiter_length in
  let rec find index =
    if index > limit then None
    else if String.sub name index delimiter_length = specialization_name_delimiter then
      Some (String.sub name 0 index)
    else find (index + 1)
  in
  find 0

let item_span_by_name program name =
  let lookup name =
    List.find_map
      (fun item ->
        match item with
        | (Func { name = item_name; span; _ } | Const { name = item_name; span; _ })
          when item_name = name ->
            Some span
        | _ -> None)
      program.items
  in
  match lookup name with
  | Some _ as span -> span
  | None ->
      Option.fold ~none:None
        ~some:(fun template -> lookup template)
        (specialization_template_name name)

let rec stmt_terminates = function
  | Return _ | Break _ | Continue _ | Fail _ -> true
  | Catch_stmt { target = Catch_return; _ } -> true
  (* `unreachable()` never falls through (D3); the name is reserved *)
  | Expr_stmt (Call (Ident ("unreachable", _), [], _), _, _) -> true
  | Block (body, _) -> block_terminates body
  | If (_, then_body, Some else_body, _) ->
      block_terminates then_body && block_terminates else_body
  | Switch (_, arms, Some default, _) ->
      block_terminates default
      && List.for_all (fun (_, body) -> block_terminates body) arms
  | _ -> false

and block_terminates body =
  match body with
  | [] -> false
  | statement :: rest ->
      if stmt_terminates statement then true else block_terminates rest

let rec copy_jumps ~select statements = List.concat_map (copy_jump ~select) statements

and copy_jump ~select = function
  | (Break (None, _) | Continue (None, _)) as statement -> select statement
  | If (_, yes, no, _) ->
      copy_jumps ~select yes @ Option.fold ~none:[] ~some:(copy_jumps ~select) no
  | Block (body, _) | Defer (body, _) | Errdefer (_, body, _) | Catch_stmt { body; _ }
    ->
      copy_jumps ~select body
  | Switch (_, arms, default, _) ->
      List.concat_map (fun (_, body) -> copy_jumps ~select body) arms
      @ Option.fold ~none:[] ~some:(copy_jumps ~select) default
  | Let _ | View _ | Assign _ | Compound_assign _ | Return _ | Expr_stmt _ | Break _
  | Continue _ | While _ | For _ | Const_for _ | Const_copy _ | Fail _ | Const_assert_stmt _ ->
      []

let copy_breaks body =
  copy_jumps ~select:(function Break (None, span) -> [ span ] | _ -> []) body

let copy_continues body =
  copy_jumps ~select:(function Continue (None, span) -> [ span ] | _ -> []) body <> []

let rec continues_to_breaks label statements =
  List.map (continue_to_break label) statements

and continue_to_break label = function
  | Continue (None, span) -> Break (Some (label, span), span)
  | If (condition, yes, no, span) ->
      If
        ( condition,
          continues_to_breaks label yes,
          Option.map (continues_to_breaks label) no,
          span )
  | Block (body, span) -> Block (continues_to_breaks label body, span)
  | Defer (body, span) -> Defer (continues_to_breaks label body, span)
  | Errdefer (binding, body, span) ->
      Errdefer (binding, continues_to_breaks label body, span)
  | Catch_stmt c -> Catch_stmt { c with body = continues_to_breaks label c.body }
  | Switch (value, arms, default, span) ->
      Switch
        ( value,
          List.map (fun (cases, body) -> (cases, continues_to_breaks label body)) arms,
          Option.map (continues_to_breaks label) default,
          span )
  | ( Let _ | View _ | Assign _ | Compound_assign _ | Return _ | Expr_stmt _ | Break _
    | Continue _ | While _ | For _ | Const_for _ | Const_copy _ | Fail _ | Const_assert_stmt _ ) as statement
    ->
      statement
