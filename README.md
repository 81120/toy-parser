# ToyParser

A parser combinator library in Elixir, featuring composable parsers for
building complex parsers from simple ones.

## Features

- **Modular Design**: Core parser combinators separated from specific parsers
- **Text Parsing**: String, character, whitespace, and quoted-string parsing
- **Number Parsing**: Integers, floats, and signed numbers
- **JSON Parser**: Complete JSON parser producing plain Elixir terms
- **Zero Dependencies**: Pure Elixir implementation
- **Documented**: Every public function has typespecs, doctests, and examples

## Getting Started

See the [User Guide](docs/guide.md) for detailed documentation and examples.

### Installation

Add to your `mix.exs`:

```elixir
def deps do
  [
    {:toy_parser, git: "https://github.com/81120/toy-parser.git", tag: "v0.1.0"}
  ]
end
```

### Basic Usage

```elixir
# String parsing
iex> ToyParser.run(ToyParser.Text.string("hello"), "hello world")
{:ok, "hello", " world"}

# Number parsing
iex> ToyParser.run(ToyParser.Num.number(), "42.5 rest")
{:ok, 42.5, " rest"}

# JSON parsing
iex> ToyParser.JSON.decode(~s({"name": "test", "value": 123}))
{:ok, %{"name" => "test", "value" => 123}}
```

### Building Complex Parsers

Combine parsers to create more complex ones:

```elixir
# Parse "key: value" pairs into a tuple
key_value =
  ToyParser.bind(ToyParser.Text.token(ToyParser.Text.string("key")), fn key ->
    ToyParser.Text.token(ToyParser.Text.string(":"))
    |> ToyParser.skip_left(ToyParser.Text.token(ToyParser.Text.string("value")))
    |> ToyParser.map(fn value -> {key, value} end)
  end)

iex> ToyParser.run(key_value, "key : value")
{:ok, {"key", "value"}, ""}
```

## Build and Test

```bash
$ mix test        # unit tests + doctests
$ mix docs        # generate API documentation
```

## Documentation

- [User Guide](docs/guide.md) - Comprehensive documentation with examples
- API Reference - Run `mix docs` and open `doc/index.html`
- Module documentation and doctests in each module's source

## Project Structure

```
lib/
├── toy_parser.ex         # Core parser combinators (run, bind, map, alt, many, ...)
├── toy_parser/
│   ├── text.ex           # String/char/whitespace/token/quoted-string parsers
│   ├── num.ex            # Number parsing
│   └── json.ex           # JSON parser producing plain Elixir terms
└── test/                 # ExUnit tests, doctests, and fixtures
```

## Migration from the Erlang version (1.x)

This library was originally implemented in Erlang (`core`, `str`, `num`,
`json` modules). The Elixir rewrite changes some behavior deliberately:

| Before (Erlang)                        | After (Elixir)                                    |
|----------------------------------------|---------------------------------------------------|
| `{:object, [{key, value}]}` tuples     | plain maps (`%{key => value}`), last duplicate key wins |
| `{:array, [...]}`, `{:string, ...}`    | plain lists / binaries                            |
| `{:null, <<>>}`                        | `nil`                                             |
| `core:seq_map/1` returned reversed values | `ToyParser.sequence/1` returns values in order |
| No string escape handling              | `\"`, `\\`, `\n`, `\t`, `\uXXXX`, ... are unescaped |
| `one_or_more(core:pure(1))` crashed    | `ToyParser.some/1` accepts zero-width parsers once and stops |

Module mapping: `core` → `ToyParser`, `str` → `ToyParser.Text`,
`num` → `ToyParser.Num`, `json` → `ToyParser.JSON`.

## Contributing

Contributions are welcome! Please:

1. Fork the repository
2. Create your feature branch
3. Add tests for new features
4. Ensure `mix test` passes
5. Submit a pull request

## License

MIT License - see [LICENSE.md](LICENSE.md) for details.
