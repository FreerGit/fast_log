open Ppxlib
open Base

let parse_format_placeholders format_str =
  let len = String.length format_str in
  let placeholders = Queue.create () in
  let i = ref 0 in
  while !i < len do
    if Char.(format_str.[!i] = '%') && !i + 1 < len
    then
      if Char.(format_str.[!i + 1] = '%')
      then i := !i + 2
      else (
        let start = !i in
        Int.incr i;
        while
          !i < len
          && Char.(
               (format_str.[!i] >= 'a' && format_str.[!i] <= 'z')
               || (format_str.[!i] >= 'A' && format_str.[!i] <= 'Z')
               || (format_str.[!i] >= '0' && format_str.[!i] <= '9')
               || format_str.[!i] = '_')
        do
          Int.incr i
        done;
        let placeholder = String.sub format_str ~pos:start ~len:(!i - start) in
        Queue.enqueue placeholders placeholder)
    else Int.incr i
  done;
  Queue.to_array placeholders
;;

let printer_from_type ~loc core_type =
  match core_type.ptyp_desc with
  | Ptyp_constr ({ txt = Lident type_name; _ }, []) ->
    Ast_builder.Default.evar ~loc ("print_" ^ type_name)
  | Ptyp_constr ({ txt = Ldot (module_path, "t"); _ }, []) ->
    Ast_builder.Default.pexp_ident ~loc (Loc.make ~loc (Ldot (module_path, "print")))
  | Ptyp_constr ({ txt = Ldot (module_path, type_name); _ }, []) ->
    Ast_builder.Default.pexp_ident
      ~loc
      (Loc.make ~loc (Ldot (module_path, "print_" ^ type_name)))
  | _ -> Location.raise_errorf ~loc "%%a requires a type annotation like (expr : Type.t)"
;;

let wrap_arg ~loc placeholder expr =
  match placeholder with
  | "%d" | "%i" -> [%expr Logger.Arg (Logger.TInt, [%e expr])]
  | "%f" -> [%expr Logger.Arg (Logger.TFloat, [%e expr])]
  | "%b" -> [%expr Logger.Arg (Logger.TBool, [%e expr])]
  | "%s" -> [%expr Logger.Arg (Logger.TString, [%e expr])]
  | "%c" -> [%expr Logger.Arg (Logger.TChar, [%e expr])]
  | "%a" ->
    (match expr.pexp_desc with
     | Pexp_constraint (value_expr, core_type) ->
       let printer = printer_from_type ~loc core_type in
       [%expr Logger.Arg (Logger.TCustom [%e printer], [%e value_expr])]
     | _ -> Location.raise_errorf ~loc "%%a requires a type annotation: (expr : Type.t)")
  | _ -> Location.raise_errorf ~loc "Unknown placeholder: %s" placeholder
;;

let expand_log ~level ~ctxt expr =
  let loc = Expansion_context.Extension.extension_point_loc ctxt in
  let rec collect_args acc expr =
    match expr.pexp_desc with
    | Pexp_apply (fn, args) ->
      let arg_exprs = Array.of_list_map ~f:snd args in
      collect_args (Array.append arg_exprs acc) fn
    | _ -> expr, acc
  in
  let format_expr, args_exprs = collect_args [||] expr in
  let format_str =
    match format_expr.pexp_desc with
    | Pexp_constant (Pconst_string (s, _, _)) -> s
    | _ -> Location.raise_errorf ~loc "First argument to [%%log] must be a string literal"
  in
  let placeholders = parse_format_placeholders format_str in
  if Array.length placeholders <> Array.length args_exprs
  then
    Location.raise_errorf
      ~loc
      "Format string has %d placeholders but %d arguments provided"
      (Array.length placeholders)
      (Array.length args_exprs);
  let wrapped_args =
    Array.mapi
      ~f:(fun i placeholder -> wrap_arg ~loc placeholder args_exprs.(i))
      placeholders
  in
  let level_expr =
    match level with
    | `Debug -> [%expr Logger.Debug]
    | `Info -> [%expr Logger.Info]
    | `Warn -> [%expr Logger.Warn]
    | `Error -> [%expr Logger.Error]
  in
  match Array.length wrapped_args with
  | 0 -> [%expr Logger.Logger_Internal.log0 [%e level_expr] [%e format_expr]]
  | 1 ->
    [%expr
      Logger.Logger_Internal.log1 [%e level_expr] [%e format_expr] [%e wrapped_args.(0)]]
  | 2 ->
    [%expr
      Logger.Logger_Internal.log2
        [%e level_expr]
        [%e format_expr]
        [%e wrapped_args.(0)]
        [%e wrapped_args.(1)]]
  | 3 ->
    [%expr
      Logger.Logger_Internal.log3
        [%e level_expr]
        [%e format_expr]
        [%e wrapped_args.(0)]
        [%e wrapped_args.(1)]
        [%e wrapped_args.(2)]]
  | 4 ->
    [%expr
      Logger.Logger_Internal.log4
        [%e level_expr]
        [%e format_expr]
        [%e wrapped_args.(0)]
        [%e wrapped_args.(1)]
        [%e wrapped_args.(2)]
        [%e wrapped_args.(3)]]
  | 5 ->
    [%expr
      Logger.Logger_Internal.log5
        [%e level_expr]
        [%e format_expr]
        [%e wrapped_args.(0)]
        [%e wrapped_args.(1)]
        [%e wrapped_args.(2)]
        [%e wrapped_args.(3)]
        [%e wrapped_args.(4)]]
  | 6 ->
    [%expr
      Logger.Logger_Internal.log6
        [%e level_expr]
        [%e format_expr]
        [%e wrapped_args.(0)]
        [%e wrapped_args.(1)]
        [%e wrapped_args.(2)]
        [%e wrapped_args.(3)]
        [%e wrapped_args.(4)]
        [%e wrapped_args.(5)]]
  | _ ->
    let args_array = Ast_builder.Default.pexp_array ~loc (Array.to_list wrapped_args) in
    [%expr Logger.log [%e level_expr] [%e format_expr] [%e args_array]]
;;

let make_extension name level =
  Extension.V3.declare
    name
    Extension.Context.expression
    Ast_pattern.(single_expr_payload __)
    (fun ~ctxt expr -> expand_log ~level ~ctxt expr)
;;

let () =
  Driver.register_transformation
    "ppx_log"
    ~extensions:
      [ make_extension "log" `Debug
      ; make_extension "log.debug" `Debug
      ; make_extension "log.info" `Info
      ; make_extension "log.warn" `Warn
      ; make_extension "log.error" `Error
      ]
;;
