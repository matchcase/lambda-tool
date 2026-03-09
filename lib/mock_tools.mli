(** Mock tool execution from JSON files.

    JSON format:
    {
      "tool_name": [
        {"ok": {"field": "value"}},
        {"error": "message"}
      ]
    }

    Each tool has a queue of responses; calls dequeue in order. *)

(** Convert a JSON value to a λ-Tool value. *)
val json_to_value : Yojson.Basic.t -> Eval.value

(** Load a mock file and return a tool executor function.
    The returned function takes a tool name and returns a tool_executor. *)
val load_mock_executor : string -> ((string -> Eval.tool_executor), string) result
