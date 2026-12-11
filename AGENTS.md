# AGENTS.md

Instructions for AI coding agents working in this repository.

## Project

ToyParser — a parser combinator library in Elixir (zero external runtime
dependencies). Rewrite of the former Erlang/rebar3 project; all Erlang
sources are gone (git history retains them).

## Commands

```bash
mix format --check-formatted      # formatting check (run `mix format` to fix)
mix compile --warnings-as-errors  # must compile with zero warnings
mix test                          # unit tests (all must pass)
mix docs                          # generate API docs into doc/ (gitignored)
```

Run all four before considering work done. CI (`.github/workflows/elixir.yml`)
runs the same gates on Elixir 1.20 / OTP 29.

## Architecture

A **parser** is an anonymous function `binary -> {:ok, value, rest} | {:error, reason, rest}`.
No structs, no behaviours — plain functions.

| Module            | Purpose                                                            |
|-------------------|--------------------------------------------------------------------|
| `ToyParser`       | Core combinators: `run/2`, `bind/2`, `map/2`, `alt/1,2`, `many/1`, `some/1`, `sep_by/2`, `sequence/1`, `reduce/3`, `lazy/1`, `skip_left/2`, `skip_right/2` |
| `ToyParser.Text`  | `string/1`, `char/1`, `digit/0`, `whitespace/0`, `token/1`, `quoted_string/0` |
| `ToyParser.Num`   | `digits/0`, `integer/0`, `float/0`, `number/0`                     |
| `ToyParser.JSON`  | JSON parser; decodes to plain Elixir terms (`decode/1`, `parse/1`, `parse!/1`) |

`test/fixtures/package.json` is a realistic JSON payload used by an
end-to-end decode test.

## Conventions

- Use the latest Elixir language features to simplify the code (e.g.
  `dbg/1`, pin operators in `case`, `if` as an expression, newer `Kernel`
  and `Enum` functions) — avoid legacy idioms when a modern equivalent is
  clearer.
- Do NOT write comments; the code and typespecs carry the documentation
  load.
- Do NOT add `@doc`/`@moduledoc`/`@typedoc` documentation to the code.
- After any update, make sure ALL checks pass: `mix format
  --check-formatted`, `mix compile --warnings-as-errors`, and `mix test`
  must be green before the work is considered done.
- Every public function: `@spec` with the `t:ToyParser.parser/1` type.
- New combinators must be generic over the parser contract and never raise
  on valid input (failures are `{:error, reason, rest}` tuples).
- `mix.lock` is gitignored (library convention); CI regenerates it.
- Format with `mix format` before committing; line length 80 (`.formatter.exs`).

## Gotchas

- **`token/1` consumes whitespace on both sides** of the inner parser.
  `ToyParser.Num.*` and `ToyParser.Text.string/1` do NOT trim whitespace.
- **Recursive parsers** must wrap self-references in `ToyParser.lazy/1` and
  must recurse on the right (left recursion loops forever at parse time).
- **`some/1`, `many/1`, `sep_by/2`** accept a zero-width success once, then
  stop (prevents infinite loops on parsers like `pure/1`).
- **JSON objects** decode to plain maps: duplicate keys collapse, last wins.
- **Elixir 1.20 type checker**: intentionally type-violating test code
  (e.g. passing a non-binary to `run/2` to assert a `FunctionClauseError`)
  emits "incompatible types" warnings — avoid such tests; guard behavior is
  implicit.

## Git

- `main` is the working branch; the Elixir rewrite landed via PR #1
  (merge commit `67ca5e5`).
- Commit messages: imperative, short subject line (see `git log`).
- Do not commit `doc/`, `_build/`, `deps/`, or `.deveco/` (gitignored).
