open Ppxlib
open Parsetree
open Ast_helper

let loc = !default_loc
let fail loc message =
  Location.raise_errorf ~loc "[sury-ppx] %s" message
let longident_parse = Longident.parse [@@ocaml.warning "-3"]
(* Generated code takes the location of the type it stands for, so that an error
   points there. Ghost keeps an editor's hover on the type instead. *)
let ghost (loc : Location.t) = {loc with loc_ghost = true}
let mkloc txt loc = {Location.txt; loc}
let mknoloc txt = mkloc txt Location.none
let lid ?(loc = Location.none) s = mkloc (Longident.parse s) loc
let makeIdentExpr ?attrs s = Exp.ident ?attrs (mknoloc (longident_parse s))

let isSchemaAttributeName txt =
  String.length txt >= 2 && String.sub txt 0 2 = "s."

(* Drops ppx input from a type before it gets embedded into generated code.
   Filters rather than clears `ptyp_attributes`, because everything that isn't
   `@s.*` (`@res.arity` on arrows, say) is the compiler's and changes what the
   annotation means. Nested arguments carry `@s.*` too, as in
   `array<@s.default("x") string>`. *)
let stripSchemaAttributes =
  let stripper =
    object
      inherit Ast_traverse.map as super

      method! core_type core_type =
        super#core_type
          {
            core_type with
            ptyp_attributes =
              core_type.ptyp_attributes
              |> List.filter (fun {attr_name = {Location.txt}} ->
                     not (isSchemaAttributeName txt));
          }
    end
  in
  stripper#core_type

let getAttributeByName attributes name =
  let filtered =
    attributes |> List.filter (fun {attr_name = {Location.txt}} -> txt = name)
  in
  match filtered with
  | [] -> Ok None
  | [attribute] -> Ok (Some attribute)
  | _ -> Error ("Too many occurrences of \"" ^ name ^ "\" attribute")

let getExpressionFromPayload {attr_name = {loc}; attr_payload = payload} =
  match payload with
  | PStr [{pstr_desc = Pstr_eval (expr, _)}] -> expr
  | _ -> fail loc "Expected expression as attribute payload"

let generateSchemaName type_name =
  match type_name with
  | "t" -> "schema"
  | _ -> type_name ^ "Schema"

(* Underscore prefix so the compiler doesn't warn when the type parameter is
   unused (e.g. `type id<'a> = string`). The body references the same name so
   used cases work too. *)
let generateTypeVarSchemaName type_var_name = "_" ^ type_var_name ^ "Schema"

(* Wrap a curried OCaml-AST `fun` in the encoding the ReScript parser emits for
   uncurried functions: `Function$(@res.arity(N) <fun>)`. Without this, ReScript
   v11+ treats PPX-emitted `Pexp_fun` as curried and rejects uncurried call
   syntax `foo(arg)`. See
   https://forum.rescript-lang.org/t/quick-migration-guide-to-uncurried-mode-for-ppx-maintainers/5067 *)
let uncurriedFun ~loc ~arity fun_expr =
  let loc = ghost loc in
  let arity_attr =
    {
      attr_name = mknoloc "res.arity";
      attr_payload =
        PStr
          [
            Str.eval
              (Exp.constant
                 (Pconst_integer (string_of_int arity, None)));
          ];
      attr_loc = loc;
    }
  in
  Exp.construct ~loc ~attrs:[arity_attr]
    (mknoloc (Longident.Lident "Function$"))
    (Some fun_expr)

type field = {
  name: string;
  runtime_name: string;
  core_type: core_type;
  is_optional: bool;
}

let getMaybeFieldAlias loc attributes =
  match getAttributeByName attributes "as" with
  | Ok (Some attribute) -> (
    match (getExpressionFromPayload attribute).pexp_desc with
    | Pexp_constant (Pconst_string (str, _, _)) -> Some str
    | _ -> fail loc "The @as attribute payload is not a string")
  | Ok None -> None
  | Error s -> fail loc s

let parseLabelDeclaration {pld_name = {txt}; pld_loc; pld_type; pld_attributes}
    =
  let maybe_field_alias = getMaybeFieldAlias pld_loc pld_attributes in
  let runtime_name =
    match maybe_field_alias with
    | Some field_alias -> field_alias
    | None -> txt
  in
  let is_optional =
    ["ns.optional"; "res.optional"]
    |> List.map (fun attr -> getAttributeByName pld_attributes attr)
    |> List.exists (function
         | Ok (Some _) -> true
         | _ -> false)
  in
  {name = txt; runtime_name; core_type = pld_type; is_optional}

let parseObjectField {pof_desc; pof_loc; pof_attributes} =
  let name, core_type =
    match pof_desc with
    | Oinherit _ -> fail pof_loc "Unsupported Oinherit object field"
    | Otag ({txt}, core_type) -> (txt, core_type)
  in
  let is_optional =
    ["ns.optional"; "res.optional"]
    |> List.map (fun attr -> getAttributeByName pof_attributes attr)
    |> List.exists (function
         | Ok (Some _) -> true
         | _ -> false)
  in
  {name; runtime_name = name; core_type; is_optional}
