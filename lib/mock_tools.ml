(** Mock tool execution from JSON files. *)

(** Convert a JSON value to a λ-Tool value. *)
let rec json_to_value (json : Yojson.Basic.t) : Eval.value =
  match json with
  | `Null -> Eval.VUnit
  | `Bool b -> Eval.VBool b
  | `Int n -> Eval.VInt n
  | `String s -> Eval.VString s
  | `Float f -> Eval.VInt (Float.to_int (Float.round f))
  | `List items -> Eval.VList (List.map json_to_value items)
  | `Assoc fields ->
    Eval.VRecord (List.map (fun (k, v) -> (k, json_to_value v)) fields)

(** Parse a single mock response entry: {"ok": ...} or {"error": ...} *)
let parse_response (json : Yojson.Basic.t) : (Eval.value, string) result =
  match json with
  | `Assoc fields ->
    (match List.assoc_opt "ok" fields with
     | Some v -> Result.Ok (json_to_value v)
     | None ->
       match List.assoc_opt "error" fields with
       | Some (`String msg) -> Result.Error msg
       | Some v -> Result.Error (Yojson.Basic.to_string v)
       | None -> Result.Error "mock response must have 'ok' or 'error' key")
  | _ -> Result.Error "mock response must be a JSON object"

(** Mutable response queues per tool. *)
type mock_state = {
  queues : (string, (Eval.value, string) result list ref) Hashtbl.t;
}

(** Load mock JSON file and build response queues. *)
let load_mocks (filename : string) : (mock_state, string) result =
  match Yojson.Basic.from_file filename with
  | exception Sys_error msg -> Result.Error msg
  | exception Yojson.Json_error msg -> Result.Error ("JSON parse error: " ^ msg)
  | json ->
  let queues = Hashtbl.create 16 in
  match json with
  | `Assoc tools ->
    let rec process = function
      | [] -> Result.Ok { queues }
      | (name, responses) :: rest ->
        (match responses with
         | `List items ->
           let parsed = List.map parse_response items in
           Hashtbl.replace queues name (ref parsed);
           process rest
         | _ -> Result.Error (Printf.sprintf "mock responses for '%s' must be a JSON array" name))
    in
    process tools
  | _ -> Result.Error "mock file must be a JSON object"

(** Create a tool executor from mock state. *)
let make_executor (state : mock_state) (tool_name : string) : Eval.tool_executor =
  fun _arg ->
    match Hashtbl.find_opt state.queues tool_name with
    | None -> Result.Error (Printf.sprintf "no mock responses for tool '%s'" tool_name)
    | Some queue_ref ->
      match !queue_ref with
      | [] -> Result.Error (Printf.sprintf "mock responses exhausted for tool '%s'" tool_name)
      | response :: rest ->
        queue_ref := rest;
        response

(** Load a mock file and return a get_tool function for the evaluator. *)
let load_mock_executor (filename : string) : ((string -> Eval.tool_executor), string) result =
  match load_mocks filename with
  | Result.Ok state -> Result.Ok (make_executor state)
  | Result.Error msg -> Result.Error msg
