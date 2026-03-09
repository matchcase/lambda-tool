(** λ-Tool CLI *)

open Lambda_tool

let usage = "Usage: lambda_tool [options] [file.ltool]"

let typecheck_only = ref false
let eval_fuel = ref 0
let mocks_file = ref ""
let json_output = ref false
let interactive = ref false

let spec = [
  ("--typecheck", Arg.Set typecheck_only, "Only type check, don't evaluate");
  ("--fuel", Arg.Set_int eval_fuel, "Set evaluation fuel (0 = unlimited)");
  ("--mocks", Arg.Set_string mocks_file, "Execute with mock tools from JSON file");
  ("--json", Arg.Set json_output, "Output results as JSON");
  ("--interactive", Arg.Set interactive, "Interactive tool callback mode (JSON over stdin/stdout)");
]

(* JSON helpers *)

let rec value_to_json (v : Eval.value) : Yojson.Basic.t =
  match v with
  | VUnit -> `Null
  | VBool b -> `Bool b
  | VInt n -> `Int n
  | VString s -> `String s
  | VRecord fields ->
    `Assoc (List.map (fun (name, v) -> (name, value_to_json v)) fields)
  | VList vs -> `List (List.map value_to_json vs)
  | VOk v -> `Assoc [("Ok", value_to_json v)]
  | VErr v -> `Assoc [("Err", value_to_json v)]
  | VClosure _ -> `String "<closure>"
  | VTool name -> `String ("<tool:" ^ name ^ ">")
  | VLinear (v, _) -> value_to_json v

let json_to_value = Mock_tools.json_to_value

let ty_to_string = Syntax.pretty_ty

let output_json json =
  print_endline (Yojson.Basic.to_string json)

let output_json_error errors =
  output_json (`Assoc [
    ("ok", `Bool false);
    ("errors", `List (List.map (fun e -> `String e) errors));
  ])

let output_json_success ?value ty eff =
  let fields = [
    ("ok", `Bool true);
    ("type", `String (ty_to_string ty));
    ("effects", `List (List.map (fun e -> `String (Syntax.pretty_eff e))
      (Effects.to_list eff)));
  ] in
  let fields = match value with
    | Some v -> fields @ [("value", value_to_json v)]
    | None -> fields
  in
  output_json (`Assoc fields)

(* Interactive tool callback mode *)

let interactive_executor tool_name arg =
  (* Write tool call request to stdout *)
  let arg_json = value_to_json arg in
  let request = `Assoc [
    ("tool_call", `Assoc [
      ("tool", `String tool_name);
      ("argument", arg_json);
    ]);
  ] in
  output_json request;
  flush stdout;
  (* Read tool result from stdin *)
  try
    let line = input_line stdin in
    let json = Yojson.Basic.from_string line in
    match json with
    | `Assoc fields ->
      (match List.assoc_opt "tool_result" fields with
       | Some (`Assoc result_fields) ->
         (match List.assoc_opt "ok" result_fields with
          | Some v -> Result.Ok (json_to_value v)
          | None ->
            match List.assoc_opt "error" result_fields with
            | Some (`String msg) -> Result.Error msg
            | Some v -> Result.Error (Yojson.Basic.to_string v)
            | None -> Result.Error "tool_result must have 'ok' or 'error' key")
       | _ -> Result.Error "response must contain 'tool_result' object")
    | _ -> Result.Error "response must be a JSON object"
  with
  | End_of_file -> Result.Error "stdin closed (no tool result received)"
  | Yojson.Json_error msg -> Result.Error ("JSON parse error: " ^ msg)

let read_stdin () =
  let buf = Buffer.create 4096 in
  (try
    while true do
      let line = input_line stdin in
      Buffer.add_string buf line;
      Buffer.add_char buf '\n'
    done
  with End_of_file -> ());
  Buffer.contents buf

let main () =
  let files = ref [] in
  Arg.parse spec (fun f -> files := f :: !files) usage;

  (* Read source: from file or stdin *)
  let source = match !files with
    | [] ->
      if Unix.isatty Unix.stdin && not !interactive then begin
        prerr_endline "Error: No input file specified (or pipe source via stdin)";
        prerr_endline usage;
        exit 1
      end;
      read_stdin ()
    | [filename] ->
      let ic = open_in filename in
      Fun.protect ~finally:(fun () -> close_in ic) (fun () ->
        really_input_string ic (in_channel_length ic))
    | _ ->
      prerr_endline "Error: Only one input file supported";
      exit 1
  in

  (* Parse *)
  match parse_string source with
  | Error msg ->
    if !json_output then
      output_json_error [msg]
    else begin
      prerr_endline msg;
      exit 1
    end
  | Ok prog ->
    (* Type check *)
    match typecheck prog with
    | Error errs ->
      if !json_output then
        output_json_error (List.map Typing.format_error errs)
      else begin
        prerr_endline "Type errors:";
        List.iter (fun e ->
          prerr_endline ("  " ^ Typing.format_error e)
        ) errs;
        exit 1
      end
    | Ok (ty, eff) ->
      if !typecheck_only then begin
        if !json_output then
          output_json_success ty eff
        else begin
          Printf.printf "Type: %s\n" (ty_to_string ty);
          Printf.printf "Effects: %s\n" (Syntax.pretty_effs eff)
        end
      end else begin
        if !eval_fuel > 0 && (!interactive || !mocks_file <> "") then
          prerr_endline "Warning: --fuel is ignored with --interactive/--mocks";
        let get_tool =
          if !interactive then
            interactive_executor
          else if !mocks_file <> "" then
            match Mock_tools.load_mock_executor !mocks_file with
            | Error msg ->
              if !json_output then begin
                output_json_error ["Mock error: " ^ msg];
                exit 1
              end else begin
                prerr_endline ("Mock error: " ^ msg);
                exit 1
              end
            | Ok get_tool -> get_tool
          else
            Eval.default_executor
        in
        let result =
          if !eval_fuel > 0 && not !interactive && !mocks_file = "" then
            Eval.eval_with_fuel !eval_fuel [] prog.Syntax.tools prog.Syntax.body
          else
            Eval.eval_with_tools get_tool [] prog.Syntax.tools prog.Syntax.body
        in
        match result with
        | Error e ->
          if !json_output then
            output_json_error [Eval.pretty_runtime_error e]
          else begin
            prerr_endline ("Runtime error: " ^ Eval.pretty_runtime_error e);
            exit 1
          end
        | Ok v ->
          if !json_output then
            output_json_success ~value:v ty eff
          else begin
            Printf.printf "Type: %s\n" (ty_to_string ty);
            Printf.printf "Effects: %s\n" (Syntax.pretty_effs eff);
            Printf.printf "Result: %s\n" (Eval.string_of_value v)
          end
      end

let () = main ()
