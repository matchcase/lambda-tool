# λ-Tool - A Type-Safe Programmatic Tool Calling Language

[![License: LGPL-3.0-or-later](https://img.shields.io/badge/License-LGPL--3.0--or--later-blue.svg)](LICENSE)
[![OCaml >= 5.0](https://img.shields.io/badge/OCaml-%3E%3D%205.0-orange.svg)](https://ocaml.org)
[![Version: 0.1.0](https://img.shields.io/badge/version-0.1.0-green.svg)](https://github.com/matchcase/lambda-tool/releases)

Large Language Models can use [Programmatic Tool Calling](https://platform.claude.com/docs/en/agents-and-tools/tool-use/programmatic-tool-calling) to write code to orchestrate multiple tool calls at once; however, with traditional Programmatic Tool Calling implementations, runtime errors are common: missing fields, unhandled exceptions, infinite loops, accidental double-writes. λ-Tool is a small, typed intermediate representation (IR) that makes these errors **impossible by construction**. The LLM generates λ-Tool code instead of Python; the type checker verifies safety *before* execution. For more details, please have a look at [this paper](paper/main.pdf).

For using this with a Python agent that already uses a Programmatic Tool Calling implementation, you can use [lambda-tool-python](https://github.com/matchcase/lambda-tool-python) as a drop in replacement. For an example of such an agent, you can look at [minilambda](https://github.com/matchcase/minilambda).

## Table of Contents

- [The Four Guarantees](#the-four-guarantees)
- [Quick Example](#quick-example)
- [Building](#building)
- [Usage](#usage)
- [Testing](#testing)
- [Language Reference](#language-reference)
- [Type System Overview](#type-system-overview)
- [Project Structure](#project-structure)
- [Related Projects](#related-projects)
- [License](#license)

## The Four Guarantees

λ-Tool provides four safety guarantees that traditional Python-based implementations don't:

| Guarantee           | Mechanism                        | What it prevents                       |
|---------------------|----------------------------------|----------------------------------------|
| No unhandled errors | Mandatory `Result` matching      | `KeyError`, unhandled exceptions       |
| No missing fields   | Row types                        | `AttributeError`, missing dict keys    |
| No unsafe retry     | Linear types                     | Double-writes, accidental re-execution |
| Termination         | Bounded iteration (no recursion) | Infinite loops                         |

## Quick Example

```
tool query: String -{Read}-> {rows: List {id: Int, name: String}};
tool send_email: {to: String, body: String} -{Write}-> {sent: Bool};

let get_name = fn row: {id: Int, name: String} => row.name in
match exec tool query "SELECT * FROM users" {
  Ok(result) => map get_name result.rows,
  Err(e) => []: String
}
```

The type checker verifies:
- `result.rows` exists (row types)
- The tool result is matched, not ignored (mandatory Result handling)
- `map` callback is pure (effectful iteration requires `traverse`)
- Effects are tracked (`Read` for query, `Write` for email)

## Building

Requires OCaml 5.x and opam.

```bash
opam install . --deps-only
eval $(opam env)
dune build
dune install          # puts lambda_tool on PATH
```

## Usage

```bash
# Type check and evaluate a program
lambda_tool program.ltool

# Type check only
lambda_tool --typecheck program.ltool

# JSON output (for programmatic use)
lambda_tool --json --typecheck program.ltool

# Pipe source from stdin
echo 'let x = 1 + 2 in x' | lambda_tool --json

# Evaluate with mock tools (see Mock Format below)
lambda_tool --mocks mocks.json program.ltool

# Interactive tool callbacks (JSON over stdin/stdout)
lambda_tool --json --interactive program.ltool

# Evaluate with fuel limit
lambda_tool --fuel 10000 program.ltool
```

### Mock JSON Format

The `--mocks` flag takes a JSON file with pre-recorded tool responses. Each tool name maps to an array of responses consumed in order:

```json
{
  "query": [
    {"ok": {"rows": [{"id": 1, "name": "Alice"}]}},
    {"ok": {"rows": []}}
  ],
  "send_email": [
    {"ok": {"sent": true}},
    {"error": "connection refused"}
  ]
}
```

Each response is `{"ok": <value>}` for success or `{"error": "<message>"}` for failure.

### Interactive Protocol

The `--interactive` flag enables a JSON callback protocol over stdin/stdout for real tool execution. The CLI writes a tool call request and blocks until the host responds:

**Tool call request** (CLI writes to stdout):
```json
{"tool_call": {"tool": "query", "argument": "SELECT * FROM users"}}
```

**Tool result response** (host writes to stdin):
```json
{"tool_result": {"ok": {"rows": [{"id": 1, "name": "Alice"}]}}}
```

Or for errors:
```json
{"tool_result": {"error": "connection refused"}}
```

After all tool calls complete, the CLI writes the final result in the standard JSON output format. Source must be provided as a file argument (stdin is reserved for tool callbacks).

## Testing

```bash
dune runtest
```

178 tests across 3 suites:
- **test_typing** (85 tests) -- unit tests for every type checker path and all 16 error variants
- **test_claims** (73 tests) -- paper guarantee verification, escape route tests, eval correctness, effect set propagation
- **test_theorems** (20 QCheck properties) -- property-based tests generating 200,000 random well-typed programs

Plus `test_adversarial.ml` -- 20 manual exploit programs testing deep type system interactions.

## Language Reference

### Types

| Syntax | Description |
|--------|-------------|
| `Unit` | Unit type (value: `()`) |
| `Bool` | Boolean (values: `true`, `false`) |
| `Int` | Integer |
| `String` | String (double-quoted) |
| `{f1: T1, f2: T2}` | Record with row types |
| `List T` | Homogeneous list |
| `Result<Ok, Err>` | Fallible result |
| `!T` | Linear type (must use exactly once) |
| `T1 -{Effects}-> T2` | Function with effect annotation |

### Operators

| Operator | Types | Notes |
|----------|-------|-------|
| `+`, `-`, `*`, `/` | `Int -> Int -> Int` | Division by zero returns 0 |
| `<`, `>`, `<=`, `>=` | `Int -> Int -> Bool` | |
| `==`, `!=` | `T -> T -> Bool` | Structural equality |
| `&&`, `\|\|` | `Bool -> Bool -> Bool` | Short-circuit |

### Expressions

```
-- Literals
(), true, false, 42, "hello"
[1, 2, 3]               -- list literal
[]: Int                  -- empty list (annotate with element type)
{name = "Alice", age = 30}

-- Bindings and functions
let x = expr in body
fn x: Type => body
f arg                    -- application (single argument)

-- Records
record.field

-- Tools
tool name: InputType -{Effects}-> OutputType;
exec tool name arg       -- always returns Result

-- Result handling (MANDATORY for every Result)
match result { Ok(x) => ..., Err(e) => ... }

-- Iteration (NO while, NO recursion)
map f list               -- pure transform
filter pred list         -- pure predicate
fold f init list         -- pure accumulation
traverse f list          -- effectful map, short-circuits on Err

-- List destructuring
[h | t]                  -- cons pattern (head element, tail list)

-- Linear resources
use resource in body     -- consume a linear (!T) value exactly once

-- Conditionals
if cond then expr1 else expr2
```

## Type System Overview

**Bidirectional checking** pushes expected types into lambdas and nil literals. The type checker uses global mutable substitution tables for unification, reset on each `check_program` call.

**Effect system**: Tools declare effects (`Read`, `Write`, `Network`). The type checker tracks effect propagation and enforces purity constraints:
- `map`, `filter`, `fold` callbacks must be pure
- `traverse` is the only effectful iteration construct

**Result types**: Every `Result` value must be consumed via pattern matching. The `result_is_consumed` analysis is path-sensitive -- a Result must be matched in *both* branches of `if`/`match`, not just one.

**Linear types**: `!T` parameters must be used exactly once. The `use x in body` expression marks the consumption point of a linear value, so the type checker can verify single-use. Context splitting ensures both branches of `if`/`match` use linear variables equally. Closure capture of linear variables is rejected (closures may execute multiple times via map/fold).

## Project Structure

```
lib/
  syntax.ml         AST, free variables, linear use counting, Result consumption analysis
  typing.ml         Bidirectional type checker with row types, linear types, effects
  eval.ml           Reference interpreter with fuel-based termination
  effects.ml        Effect system (Read, Write, Network)
  context.ml        Typing context (variable bindings, tool declarations)
  lexer.mll         Lexer (ocamllex)
  parser.mly        Parser (Menhir)
  mock_tools.ml     Mock tool executor for experiments
  lambda_tool.ml    Public API (parse, evaluate, type check)
test/
  test_typing.ml    Type checker unit tests
  test_claims.ml    Paper claim verification and eval correctness tests
  test_theorems.ml  Property-based theorem validation (QCheck)
  test_adversarial.ml  Manual soundness exploit tests
bin/
  main.ml           CLI tool
```

## Related Projects

- [lambda-tool-python](https://github.com/matchcase/lambda-tool-python): Python bindings wrapping the CLI
- [minilambda](https://github.com/matchcase/minilambda): Minimal agent demo using Claude + λ-Tool

## Design Principles

λ-Tool is designed for **synthesis** (LLM code generation), not human programming:

- **Minimal surface area**: fewer constructs means fewer generation errors
- **Constraint-oriented**: every restriction prevents a real PTC failure mode
- **No general recursion**: only `map`, `filter`, `fold`, `traverse`
- **Total functions**: even division by zero returns 0 (like SQLite)
- **Bidirectional type checking**: expected types flow into lambdas and nil literals

## License

This project is licensed under the GNU Lesser General Public License v3.0. See [LICENSE](LICENSE) for the full text.
© Sarthak Shah (matchcase), 2026.

