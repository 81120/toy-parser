# ToyParser Guide

## Overview

ToyParser is a parser combinator library implemented in Elixir. Parser
combinators are a way to build complex parsers by combining smaller, simpler
parsers. The library provides a set of basic parsers and combinators that can
be used to build more complex parsers.

## The Parser Contract

A **parser** is an anonymous function that takes a binary input and returns:

```elixir
{:ok, value, rest} | {:error, reason, rest}
```

- `value` is the parsed result
- `reason` describes the failure
- `rest` is the remaining (unconsumed) input

Parsers are plain functions, so they compose freely without any struct or
behaviour ceremony.

## Project Structure

### Core Module (`ToyParser`)

The foundation of the parser combinator library, providing:

- Basic parser types and operations
- Monadic operations (`pure/1`, `bind/2`)
- Parser combinators (`alt/1`, `sequence/1`, `reduce/3`)
- Repetition (`many/1`, `some/1`, `sep_by/2`)
- Recursion support (`lazy/1`)

Key functions:

```elixir
ToyParser.pure(value)            # A parser that always succeeds with a value
ToyParser.bind(parser, next)     # Chain parsers together
ToyParser.map(parser, fun)       # Transform parser results
ToyParser.alt(parsers)           # Try multiple parsers until one succeeds
```

### Text Module (`ToyParser.Text`)

Provides string-level parsing utilities:

- Exact string matching (`string/1`)
- Single character matching (`char/1`, `digit/0`)
- Whitespace handling (`whitespace/0`)
- Token parsing with surrounding whitespace (`token/1`)
- Quoted strings with escape sequences (`quoted_string/0`)

Key functions:

```elixir
ToyParser.Text.string("hello")   # Match an exact string
ToyParser.Text.token(parser)     # Parse with whitespace handling
ToyParser.Text.whitespace()      # Consume whitespace
```

### Number Module (`ToyParser.Num`)

Handles numeric parsing:

- Integer parsing with optional sign (`integer/0`)
- Floating point parsing (`float/0`)
- Digit sequence parsing (`digits/0`)
- Either integer or float (`number/0`)

### JSON Module (`ToyParser.JSON`)

Implements a JSON parser using the combinator library, decoding into plain
Elixir terms:

| JSON     | Elixir                |
|----------|-----------------------|
| `null`   | `nil`                 |
| `true`   | `true`                |
| `false`  | `false`               |
| number   | `integer` or `float`  |
| string   | UTF-8 `binary`        |
| array    | `list`                |
| object   | `map` (binary keys)   |

Key functions:

```elixir
ToyParser.JSON.value()     # Parse any JSON value
ToyParser.JSON.parse(input)   # Run the value parser, returning the rest
ToyParser.JSON.decode(input)  # Decode a complete document
```

## Usage Examples

### Basic String Parsing

```elixir
# Parse a simple string
iex> parser = ToyParser.Text.string("hello")
iex> ToyParser.run(parser, "hello world")
{:ok, "hello", " world"}

# Parse with whitespace
iex> parser = ToyParser.Text.token(ToyParser.Text.string("hello"))
iex> ToyParser.run(parser, "  hello  world")
{:ok, "hello", "world"}
```

### Number Parsing

```elixir
# Parse an integer
iex> ToyParser.run(ToyParser.Num.integer(), "123 rest")
{:ok, 123, " rest"}

# Parse a float
iex> ToyParser.run(ToyParser.Num.float(), "123.45 rest")
{:ok, 123.45, " rest"}
```

### JSON Parsing

```elixir
# Decode a complete JSON document
iex> ToyParser.JSON.decode(~s({"name": "test", "value": 123}))
{:ok, %{"name" => "test", "value" => 123}}
```

## Building Complex Parsers

The library's power comes from combining parsers. Here's how to build
more complex parsers:

### Sequence of Parsers

```elixir
# Parse "key: value"
key_value =
  ToyParser.sequence([
    ToyParser.Text.token(ToyParser.Text.string("key")),
    ToyParser.Text.token(ToyParser.Text.string(":")),
    ToyParser.Text.token(ToyParser.Text.string("value"))
  ])
```

### Alternative Parsers

```elixir
# Parse either "yes" or "no"
yes_no =
  ToyParser.alt([
    ToyParser.Text.string("yes"),
    ToyParser.Text.string("no")
  ])
```

### Repetition

```elixir
# Parse comma-separated values
comma_separated =
  ToyParser.sep_by(
    ToyParser.Text.token(ToyParser.Text.string("value")),
    ToyParser.Text.string(",")
  )
```

### Recursive Parsers

Use `ToyParser.lazy/1` whenever a parser refers to itself (directly or
indirectly); without it, building the parser would loop forever. Prefer
right recursion (the self-reference comes *after* consuming input), as
left recursion would loop forever at parse time:

```elixir
def expression do
  ToyParser.alt([
    parenthesized(),
    ToyParser.Num.number()
  ])
end

defp parenthesized do
  ToyParser.Text.token(ToyParser.Text.string("("))
  |> ToyParser.skip_left(ToyParser.lazy(&expression/0))
  |> ToyParser.skip_right(ToyParser.Text.token(ToyParser.Text.string(")")))
end

ToyParser.run(expression(), "(1)")
#=> {:ok, 1, ""}
```

## Error Handling

Parsers return either:

- `{:ok, value, rest}` on success
- `{:error, reason, rest}` on failure

Error messages describe what was expected, and `rest` is the remaining
unparsed input at the point of failure for debugging.

## Best Practices

1. **Composition**: Build complex parsers from simple ones
2. **Whitespace**: Use `ToyParser.Text.token/1` to handle whitespace
   automatically
3. **Recursion**: Wrap self-references in `ToyParser.lazy/1`
4. **Type Specifications**: Use the provided `t:ToyParser.parser/1` type for
   better code clarity
5. **Testing**: Test parsers with both valid and invalid inputs; doctests
   make great examples

## Contributing

Contributions are welcome! Please ensure:

- Tests are included
- Type specifications are provided
- Documentation is updated
- Code follows the existing style (`mix format`)

## License

This project is licensed under MIT License. See LICENSE.md for details.
