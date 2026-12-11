defmodule ToyParser.JSON do
  alias ToyParser.Text

  @type t :: nil | boolean | number | binary | [t] | %{optional(binary) => t}

  @spec null() :: ToyParser.parser(nil)
  def null do
    Text.token(Text.string("null"))
    |> ToyParser.map(fn _ -> nil end)
  end

  @spec true_literal() :: ToyParser.parser(true)
  def true_literal do
    Text.token(Text.string("true"))
    |> ToyParser.map(fn _ -> true end)
  end

  @spec false_literal() :: ToyParser.parser(false)
  def false_literal do
    Text.token(Text.string("false"))
    |> ToyParser.map(fn _ -> false end)
  end

  @spec boolean() :: ToyParser.parser(boolean)
  def boolean do
    ToyParser.alt(true_literal(), false_literal())
  end

  @spec number() :: ToyParser.parser(number)
  def number do
    Text.token(ToyParser.Num.number())
  end

  @spec string() :: ToyParser.parser(binary)
  def string do
    Text.token(Text.quoted_string())
  end

  @spec array() :: ToyParser.parser([t()])
  def array do
    inner =
      Text.string("[")
      |> ToyParser.skip_left(elements())
      |> ToyParser.skip_right(Text.string("]"))

    Text.token(inner)
  end

  @spec object() :: ToyParser.parser(%{optional(binary) => t()})
  def object do
    inner =
      Text.string("{")
      |> ToyParser.skip_left(pairs())
      |> ToyParser.skip_right(Text.string("}"))
      |> ToyParser.map(&Map.new/1)

    Text.token(inner)
  end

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

  @spec parse(binary) :: ToyParser.result(t())
  def parse(input) when is_binary(input) do
    ToyParser.run(value(), input)
  end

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
    defexception [:message]
  end
end
