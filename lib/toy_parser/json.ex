defmodule ToyParser.JSON do
  @moduledoc """
  A JSON parser built on `ToyParser` combinators.

  JSON values are decoded into **plain Elixir terms**:

  | JSON     | Elixir                |
  |----------|-----------------------|
  | `null`   | `nil`                 |
  | `true`   | `true`                |
  | `false`  | `false`               |
  | number   | `integer` or `float`  |
  | string   | UTF-8 `binary`        |
  | array    | `list`                |
  | object   | `map` (binary keys)   |

  Objects become plain maps: duplicate keys collapse and the last
  occurrence wins.

  ## Example

      iex> input = ~s({"name": "test", "values": [1, 2, 3]})
      iex> {:ok, json, ""} = ToyParser.JSON.parse(input)
      iex> json
      %{"name" => "test", "values" => [1, 2, 3]}
  """

  alias ToyParser
  alias ToyParser.Text

  @typedoc "A decoded JSON value."
  @type t :: nil | boolean | number | binary | [t] | %{optional(binary) => t}

  @doc """
  Parses the JSON `null` literal into `nil`.

  ## Examples

      iex> ToyParser.run(ToyParser.JSON.null(), "null rest")
      {:ok, nil, "rest"}
  """
  @spec null() :: ToyParser.parser(nil)
  def null do
    Text.token(Text.string("null"))
    |> ToyParser.map(fn _ -> nil end)
  end

  @doc """
  Parses the JSON `true` literal.

  ## Examples

      iex> ToyParser.run(ToyParser.JSON.true_literal(), "true rest")
      {:ok, true, "rest"}
  """
  @spec true_literal() :: ToyParser.parser(true)
  def true_literal do
    Text.token(Text.string("true"))
    |> ToyParser.map(fn _ -> true end)
  end

  @doc """
  Parses the JSON `false` literal.

  ## Examples

      iex> ToyParser.run(ToyParser.JSON.false_literal(), "false rest")
      {:ok, false, "rest"}
  """
  @spec false_literal() :: ToyParser.parser(false)
  def false_literal do
    Text.token(Text.string("false"))
    |> ToyParser.map(fn _ -> false end)
  end

  @doc """
  Parses a JSON boolean (`true` or `false`).

  ## Examples

      iex> ToyParser.run(ToyParser.JSON.boolean(), "true rest")
      {:ok, true, "rest"}

      iex> ToyParser.run(ToyParser.JSON.boolean(), "false rest")
      {:ok, false, "rest"}
  """
  @spec boolean() :: ToyParser.parser(boolean)
  def boolean do
    ToyParser.alt(true_literal(), false_literal())
  end

  @doc """
  Parses a JSON number into an Elixir `integer` or `float`.

  ## Examples

      iex> ToyParser.run(ToyParser.JSON.number(), "123.45 rest")
      {:ok, 123.45, "rest"}

      iex> ToyParser.run(ToyParser.JSON.number(), "42 rest")
      {:ok, 42, "rest"}
  """
  @spec number() :: ToyParser.parser(number)
  def number do
    Text.token(ToyParser.Num.number())
  end

  @doc """
  Parses a JSON string (double-quoted, with escape sequences) into a
  UTF-8 binary.

  ## Examples

      iex> ToyParser.run(ToyParser.JSON.string(), ~s("test" rest))
      {:ok, "test", "rest"}

      iex> ToyParser.run(ToyParser.JSON.string(), ~S("a\\"b" rest))
      {:ok, ~s(a"b), "rest"}
  """
  @spec string() :: ToyParser.parser(binary)
  def string do
    Text.token(Text.quoted_string())
  end

  @doc """
  Parses a JSON array into a list.

  ## Examples

      iex> ToyParser.run(ToyParser.JSON.array(), "[] rest")
      {:ok, [], "rest"}

      iex> ToyParser.run(ToyParser.JSON.array(), "[1, 2] rest")
      {:ok, [1, 2], "rest"}
  """
  @spec array() :: ToyParser.parser([t()])
  def array do
    inner =
      Text.string("[")
      |> ToyParser.skip_left(elements())
      |> ToyParser.skip_right(Text.string("]"))

    Text.token(inner)
  end

  @doc """
  Parses a JSON object into a map with binary keys.

  Duplicate keys collapse; the last occurrence wins.

  ## Examples

      iex> ToyParser.run(ToyParser.JSON.object(), "{} rest")
      {:ok, %{}, "rest"}

      iex> ToyParser.run(ToyParser.JSON.object(), ~s({"key": 42} rest))
      {:ok, %{"key" => 42}, "rest"}
  """
  @spec object() :: ToyParser.parser(%{optional(binary) => t()})
  def object do
    inner =
      Text.string("{")
      |> ToyParser.skip_left(pairs())
      |> ToyParser.skip_right(Text.string("}"))
      |> ToyParser.map(&Map.new/1)

    Text.token(inner)
  end

  @doc """
  Parses any JSON value.

  Used for recursive references from `array/0` and `object/0` via
  `ToyParser.lazy/1`.

  ## Examples

      iex> ToyParser.run(ToyParser.JSON.value(), ~s([1, {"a": true}]))
      {:ok, [1, %{"a" => true}], ""}
  """
  @spec value() :: ToyParser.parser(t())
  def value do
    ToyParser.alt([
      ToyParser.lazy(&object/0),
      ToyParser.lazy(&array/0),
      string(),
      number(),
      boolean(),
      null()
    ])
  end

  @doc """
  Parses any JSON value from `input`, returning the decoded value and the
  remaining input.

  ## Examples

      iex> ToyParser.JSON.parse(~s({"key": 42} rest))
      {:ok, %{"key" => 42}, "rest"}
  """
  @spec parse(binary) :: ToyParser.result(t())
  def parse(input) when is_binary(input) do
    ToyParser.run(value(), input)
  end

  @doc """
  Parses a complete JSON document, raising on failure.

  The entire input must be consumed (trailing whitespace is allowed).

  ## Examples

      iex> ToyParser.JSON.parse!(~s({"key": 42}))
      %{"key" => 42}

      iex> ToyParser.JSON.parse!("not json")
      ** (ToyParser.JSON.ParseError) expected "null", rest: "not json"
  """
  @spec parse!(binary) :: t()
  def parse!(input) when is_binary(input) do
    case decode(input) do
      {:ok, value} ->
        value

      {:error, reason, rest} ->
        raise ToyParser.JSON.ParseError,
          message: "#{reason}, rest: #{inspect(rest)}"
    end
  end

  @doc """
  Decodes a complete JSON document into an Elixir term.

  Unlike `parse/1`, the entire input must be consumed (trailing whitespace
  is allowed); trailing garbage is an error.

  ## Examples

      iex> ToyParser.JSON.decode(~s({"key": 42}   ))
      {:ok, %{"key" => 42}}

      iex> ToyParser.JSON.decode(~s({"key": 42} oops))
      {:error, "unexpected trailing input: \\"oops\\"", "oops"}
  """
  @spec decode(binary) :: {:ok, t()} | {:error, term, binary}
  def decode(input) when is_binary(input) do
    case parse(input) do
      {:ok, value, rest} ->
        if blank?(rest) do
          {:ok, value}
        else
          {:error, "unexpected trailing input: #{inspect(rest)}", rest}
        end

      {:error, reason, rest} ->
        {:error, reason, rest}
    end
  end

  defp elements do
    ToyParser.alt([
      ToyParser.sep_by(value(), Text.string(",")),
      ToyParser.pure([])
    ])
  end

  defp pairs do
    ToyParser.alt([
      ToyParser.sep_by(key_value(), Text.string(",")),
      ToyParser.pure([])
    ])
  end

  defp key_value do
    Text.token(Text.quoted_string())
    |> ToyParser.bind(fn key ->
      Text.token(Text.string(":"))
      |> ToyParser.skip_left(value())
      |> ToyParser.map(fn value -> {key, value} end)
    end)
  end

  defp blank?(input) do
    case Text.whitespace().(input) do
      {:ok, "", rest} -> rest == ""
    end
  end

  defmodule ParseError do
    @moduledoc """
    Raised by `ToyParser.JSON.parse!/1` on invalid input.
    """
    defexception [:message]
  end
end
