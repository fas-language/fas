(* Fas file aliases: `use "vec.fas" as v`.

   A plain `use` keeps the old rule: the used file and everything it uses
   with plain `use`s share one flat namespace with the user (the file's
   "flat closure"). An aliased `use` puts the file's flat closure behind the
   alias: the user reaches those names only as `v.name` (`v.Vec[u8]`,
   `v.vec_push(...)`), and they never leak further.

   This pass runs on the loaded files, before the files are merged into one
   item list. It gives every file outside the root's flat closure a module
   prefix and renames that file's items to `prefix.name` (Func with
   Internal linkage, Const, Global with Internal_global linkage, Struct,
   Opaque, Type_alias, Enum). Then every reference is rewritten to the
   internal name it resolves to, scope-aware (a local or parameter shadows a
   top-level name). Files in the root's flat closure keep their names, so a
   program with no aliases is unchanged.

   Error names stay one program-wide set: `error X` may already be declared
   in several files, so they are never renamed. Items with C linkage keep
   their names (they are link-level symbols). *)

module SS = Set.Make (String)

type edge = { target : string; alias : (string * Span.t) option }

let prefixes = Names.module_prefixes

let renamable = function
  | Ast.Func { linkage = Ast.Internal; _ }
  | Ast.Global { linkage = Ast.Internal_global; _ }
  | Ast.Const _ | Ast.Struct _ | Ast.Opaque _ | Ast.Type_alias _ | Ast.Enum _ ->
      true
  | _ -> false

let item_name = function
  | Ast.Func { name; _ }
  | Ast.Global { name; _ }
  | Ast.Const { name; _ }
  | Ast.Struct { name; _ }
  | Ast.Opaque { name; _ }
  | Ast.Type_alias { name; _ }
  | Ast.Enum { name; _ } ->
      Some name
  | _ -> None

let sanitize stem =
  let b = Buffer.create (String.length stem) in
  String.iter
    (fun c ->
      match c with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> Buffer.add_char b c
      | _ -> Buffer.add_char b '_')
    stem;
  let s = Buffer.contents b in
  if s = "" || (match s.[0] with '0' .. '9' -> true | _ -> false) then "m" ^ s else s

let generic_names params =
  List.map
    (function
      | Ast.Type_param { name; _ } -> name
      | Ast.Const_param { name; _ } -> name
      | Ast.Fn_param { name; _ } -> name)
    params

let resolve ~root ~(files : (string * Ast.item list) list)
    ~(edges : (string, edge list) Hashtbl.t) =
  Hashtbl.reset prefixes;
  let any_alias =
    Hashtbl.fold (fun _ es acc -> acc || List.exists (fun e -> e.alias <> None) es) edges false
  in
  if not any_alias then Ok files
  else
    let errors = ref [] in
    let error span message = errors := Diag.error span message :: !errors in
    let edges_of f = Option.value ~default:[] (Hashtbl.find_opt edges f) in
    let closure_cache = Hashtbl.create 16 in
    let flat_closure f =
      match Hashtbl.find_opt closure_cache f with
      | Some c -> c
      | None ->
          let seen = Hashtbl.create 16 in
          let order = ref [] in
          let rec go f =
            if not (Hashtbl.mem seen f) then (
              Hashtbl.add seen f ();
              order := f :: !order;
              List.iter (fun e -> if e.alias = None then go e.target) (edges_of f))
          in
          go f;
          let c = List.rev !order in
          Hashtbl.add closure_cache f c;
          c
    in
    let plain = Hashtbl.create 16 in
    List.iter (fun f -> Hashtbl.replace plain f ()) (flat_closure root);
    (* names a module prefix must avoid: C's `c.` and every C alias *)
    let taken = Hashtbl.create 16 in
    Hashtbl.replace taken "c" ();
    List.iter
      (fun (_, items) ->
        List.iter
          (function
            | Ast.Use { alias = Some (name, _); c_header = Some _; _ } ->
                Hashtbl.replace taken name ()
            | _ -> ())
          items)
      files;
    let prefix_of = Hashtbl.create 16 in
    List.iter
      (fun (f, _) ->
        if not (Hashtbl.mem plain f) then (
          let stem = sanitize (Filename.remove_extension (Filename.basename f)) in
          let rec pick n =
            let candidate = if n = 1 then stem else stem ^ string_of_int n in
            if Hashtbl.mem taken candidate then pick (n + 1) else candidate
          in
          let prefix = pick 1 in
          Hashtbl.replace taken prefix ();
          Hashtbl.replace prefixes prefix ();
          Hashtbl.replace prefix_of f prefix))
      files;
    let internal f name =
      match Hashtbl.find_opt prefix_of f with Some p -> p ^ "." ^ name | None -> name
    in
    (* per file: declared name -> internal name *)
    let decls = Hashtbl.create 16 in
    List.iter
      (fun (f, items) ->
        let table = Hashtbl.create 64 in
        List.iter
          (fun item ->
            match item_name item with
            | Some name ->
                let i = if renamable item then internal f name else name in
                if not (Hashtbl.mem table name) then Hashtbl.add table name i
            | None -> ())
          items;
        Hashtbl.replace decls f table)
      files;
    let display = Hashtbl.create 16 in
    List.iter
      (fun (f, items) ->
        match items with
        | item :: _ -> Hashtbl.replace display f (Ast.item_span item).Span.file
        | [] -> Hashtbl.replace display f f)
      files;
    let show f = Option.value ~default:f (Hashtbl.find_opt display f) in
    (* the names visible unqualified from file [f]: its flat closure *)
    let lookup_in f name span =
      let found =
        List.filter_map
          (fun g ->
            Option.map (fun i -> (g, i))
              (Option.bind (Hashtbl.find_opt decls g) (fun t -> Hashtbl.find_opt t name)))
          (flat_closure f)
      in
      match found with
      | [] -> None
      | (_, i) :: rest when List.for_all (fun (_, j) -> j = i) rest -> Some i
      | (g1, _) :: (g2, _) :: _ ->
          error span
            (Printf.sprintf
               "`%s` is declared in both `%s` and `%s`, which this file reaches \
                through plain `use`s; reach one of them through an alias (`use \
                \"...\" as m`)"
               name (show g1) (show g2));
          None
      | [ _ ] -> assert false
    in
    let rewrite_file (f, items) =
      let aliases =
        List.filter_map
          (function
            | Ast.Use { alias = Some (name, span); c_header = None; _ } as u ->
                Some (name, (span, u))
            | _ -> None)
          items
      in
      let alias_targets =
        List.filter_map
          (fun e -> Option.map (fun (name, _) -> (name, e.target)) e.alias)
          (edges_of f)
      in
      let c_aliases =
        List.filter_map
          (function
            | Ast.Use { alias = Some (name, _); c_header = Some _; _ } -> Some name
            | _ -> None)
          items
      in
      (* alias checks *)
      let rec check_dups = function
        | [] -> ()
        | (name, (span, _)) :: rest ->
            if List.mem_assoc name rest then
              error span (Printf.sprintf "alias `%s` is used twice in this file" name);
            check_dups rest
      in
      check_dups aliases;
      List.iter
        (fun (name, (span, _)) ->
          if List.mem name c_aliases then
            error span (Printf.sprintf "alias `%s` is also this file's C alias" name)
          else if lookup_in f name span <> None then
            error span
              (Printf.sprintf
                 "alias `%s` has the name of a top-level name visible in this file; \
                  choose another alias"
                 name))
        aliases;
      let is_alias name = List.mem_assoc name alias_targets in
      if aliases <> [] then
        List.iter
          (fun item ->
            List.iter
              (fun (name, span) ->
                if is_alias name then
                  error span
                    (Printf.sprintf
                       "`%s` is this file's alias for a Fas file; a local or \
                        parameter may not reuse the name"
                       name))
              (C_names.bound_in_item item))
          items;
      let qualified alias name span =
        let target = List.assoc alias alias_targets in
        match lookup_in target name span with
        | Some i -> i
        | None ->
            error span
              (Printf.sprintf "`%s.%s`: `%s` names no item in `%s` or the files it uses"
                 alias name name (show target));
            name
      in
      let plain_ref locals name span =
        if SS.mem name locals then name
        else match lookup_in f name span with Some i -> i | None -> name
      in
      let mapper locals =
        {
          Ast.on_expr =
            (function
            | Ast.Field (Ast.Ident (alias, _), name, span)
              when is_alias alias && not (SS.mem alias locals) ->
                Some (Ast.Ident (qualified alias name span, span))
            | Ast.Ident (name, span) -> Some (Ast.Ident (plain_ref locals name span, span))
            | _ -> None);
          on_ty =
            (fun ty ->
              let rename name span =
                match C_names.split_dotted name with
                | Some (alias, n) when is_alias alias -> qualified alias n span
                | Some _ -> name
                | None -> plain_ref locals name span
              in
              match ty with
              | Ast.Named_type (name, span) -> Some (Ast.Named_type (rename name span, span))
              | _ -> None);
          on_arg =
            (function
            | Ast.Const_arg (Ast.Field (Ast.Ident (alias, _), name, span))
              when is_alias alias && not (SS.mem alias locals) ->
                Some (Ast.Name_arg (qualified alias name span, span))
            | Ast.Name_arg (name, span) when name <> ".." && name <> "fails" ->
                Some (Ast.Name_arg (plain_ref locals name span, span))
            | _ -> None);
          on_target =
            (function
            | Ast.Target_field (Ast.Ident (alias, _), name, span)
              when is_alias alias && not (SS.mem alias locals) ->
                Some (Ast.Target_ident (qualified alias name span, span))
            | Ast.Target_ident (name, span) ->
                Some (Ast.Target_ident (plain_ref locals name span, span))
            | _ -> None);
          on_item_name =
            (fun name ->
              match Hashtbl.find_opt (Hashtbl.find decls f) name with
              | Some i -> i
              | None -> name);
        }
      in
      (* Applied_type names: map_ty hands the node to on_ty first, and a
         [Some] stops the walk, so rename the head here and map the arguments
         ourselves *)
      let rec mapper_full locals =
        let m = mapper locals in
        {
          m with
          on_ty =
            (function
            | Ast.Applied_type (name, span, args, args_span) ->
                let name =
                  match C_names.split_dotted name with
                  | Some (alias, n) when is_alias alias -> qualified alias n span
                  | Some _ -> name
                  | None -> plain_ref locals name span
                in
                let mm = mapper_full locals in
                Some (Ast.Applied_type (name, span, List.map (Ast.map_arg mm) args, args_span))
            | ty -> m.on_ty ty);
        }
      in
      let ex locals e = Ast.map_expr (mapper_full locals) e in
      let ty locals t = Ast.map_ty (mapper_full locals) t in
      let target locals t = Ast.map_target (mapper_full locals) t in
      (* a scope-aware walk over a body: names bound so far shadow top-level
         names *)
      let rec stmts locals body =
        let _, rev =
          List.fold_left
            (fun (locals, acc) st ->
              let st, locals = stmt locals st in
              (locals, st :: acc))
            (locals, []) body
        in
        List.rev rev
      and stmt locals st =
        let ex = ex locals and sts = stmts locals in
        match st with
        | Ast.Let l ->
            ( Ast.Let { l with ty = ty locals l.ty; init = Option.map ex l.init },
              SS.add l.name locals )
        | Ast.View v -> (Ast.View { v with place = ex v.place }, SS.add v.name locals)
        | Ast.Assign (t, e, s) -> (Ast.Assign (target locals t, ex e, s), locals)
        | Ast.Compound_assign (t, op, e, s1, s2) ->
            (Ast.Compound_assign (target locals t, op, ex e, s1, s2), locals)
        | Ast.Return (e, s) -> (Ast.Return (Option.map ex e, s), locals)
        | Ast.If (c, a, b, s) -> (Ast.If (ex c, sts a, Option.map sts b, s), locals)
        | Ast.While (l, c, body, s) -> (Ast.While (l, ex c, sts body, s), locals)
        | Ast.Break _ | Ast.Continue _ -> (st, locals)
        | Ast.Defer (body, s) -> (Ast.Defer (sts body, s), locals)
        | Ast.Expr_stmt (e, s1, s2) -> (Ast.Expr_stmt (ex e, s1, s2), locals)
        | Ast.Block (body, s) -> (Ast.Block (sts body, s), locals)
        | Ast.For (l, init, c, step, body, s) ->
            let init, inner =
              match init with
              | Some i ->
                  let i, inner = stmt locals i in
                  (Some i, inner)
              | None -> (None, locals)
            in
            let step = Option.map (fun st -> fst (stmt inner st)) step in
            ( Ast.For (l, init, Option.map (ex_in inner) c, step, stmts inner body, s),
              locals )
        | Ast.Switch (scr, arms, default, s) ->
            ( Ast.Switch
                ( ex scr,
                  List.map (fun (es, body) -> (List.map ex es, sts body)) arms,
                  Option.map sts default,
                  s ),
              locals )
        | Ast.Const_for c ->
            ( Ast.Const_for
                {
                  c with
                  ty = ty locals c.ty;
                  low = ex c.low;
                  high = ex c.high;
                  body = stmts (SS.add c.name locals) c.body;
                },
              locals )
        | Ast.Const_copy c ->
            ( Ast.Const_copy
                { c with ty = ty locals c.ty; body = stmts (SS.add c.name locals) c.body },
              locals )
        | Ast.Fail (e, s) -> (Ast.Fail (ex e, s), locals)
        | Ast.Const_assert_stmt c -> (Ast.Const_assert_stmt { c with cond = ex c.cond }, locals)
        | Ast.Errdefer (b, body, s) ->
            let inner = match b with Some (n, _) -> SS.add n locals | None -> locals in
            (Ast.Errdefer (b, stmts inner body, s), locals)
        | Ast.Catch_stmt c ->
            let tgt, after =
              match c.target with
              | Ast.Catch_let l ->
                  (Ast.Catch_let { l with ty = ty locals l.ty }, SS.add l.name locals)
              | Ast.Catch_assign t -> (Ast.Catch_assign (target locals t), locals)
              | (Ast.Catch_discard | Ast.Catch_return) as t -> (t, locals)
            in
            let inner =
              match c.binding with Some (n, _) -> SS.add n locals | None -> locals
            in
            ( Ast.Catch_stmt { c with target = tgt; call = ex c.call; body = stmts inner c.body },
              after )
      and ex_in locals e = ex locals e in
      let item it =
        let generics =
          match it with
          | Ast.Func { generic_params; _ } | Ast.Struct { generic_params; _ } ->
              SS.of_list (generic_names generic_params)
          | _ -> SS.empty
        in
        let mapped = Ast.map_item (mapper_full generics) it in
        match (it, mapped) with
        | Ast.Func { params; body = Ast.Statements body; _ }, Ast.Func f ->
            let locals =
              List.fold_left
                (fun acc (p : Ast.param) -> SS.add p.name acc)
                generics params
            in
            Ast.Func { f with body = Ast.Statements (stmts locals body) }
        | Ast.Const { fill = Some fill; _ }, Ast.Const c ->
            Ast.Const { c with fill = Some (stmts SS.empty fill) }
        | _, mapped -> mapped
      in
      let items = List.map item items in
      ignore aliases;
      (f, items)
    in
    let files = List.map rewrite_file files in
    match !errors with [] -> Ok files | errs -> Error (List.rev errs)
