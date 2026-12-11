defmodule ToyParser.Num do
  @moduledoc """
  Number parsing built from `ToyParser.Text` primitives.

  Provides parsers for:

    * Sequences of digits (`digits/0`)
    * Integers with optional sign (`integer/0`)
    * Floating point numbers with optional sign (`float/0`)
    * Either of the two (`number/0`)
  """

  alias ToyParser
  alias ToyParser.Text

  @doc """
  Parses one or more consecutive ASCII digits, returning them as a binary.

  ## Examples

      iex> ToyParser.run(ToyParser.Num.digits(), "123 rest")
      {:ok, "123", " rest"}

      iex> ToyParser.run(ToyParser.Num.digits(), "abc")
      {:error, "expected at least one", "abc"}
  """
  @spec digits() :: ToyParser.parser(binary)
  def digits do
    Text.digit()
    |> ToyParser.some()
    |> ToyParser.map(&Enum.join/1)
  end

  @doc """
  Parses an optionally signed integer.

  ## Examples

      iex> ToyParser.run(ToyParser.Num.integer(), "123 rest")
      {:ok, 123, " rest"}

      iex> ToyParser.run(ToyParser.Num.integer(), "-123 rest")
      {:ok, -123, " rest"}

      iex> ToyParser.run(ToyParser.Num.integer(), "abc")
      {:error, "expected at least one", "abc"}
  """
  @spec integer() :: ToyParser.parser(integer)
  def integer do
    [sign(), digits()]
    |> ToyParser.reduce("", &<>/2)
    |> ToyParser.map(&String.to_integer/1)
  end

  @doc """
  Parses an optionally signed floating point number.

  Both an integral and a fractional part are required (`123.45` parses,
  `123.` does not).

  ## Examples

      iex> ToyParser.run(ToyParser.Num.float(), "123.45 rest")
      {:ok, 123.45, " rest"}

      iex> ToyParser.run(ToyParser.Num.float(), "-123.45 rest")
      {:ok, -123.45, " rest"}

      iex> ToyParser.run(ToyParser.Num.float(), "123")
      {:error, "expected \\".\\"", ""}
  """
  @spec float() :: ToyParser.parser(float)
  def float do
    [sign(), digits(), Text.string("."), digits()]
    |> ToyParser.reduce("", &<>/2)
    |> ToyParser.map(&String.to_float/1)
  end

  @doc """
  Parses either a float or an integer, whichever matches first.

  ## Examples

      iex> ToyParser.run(ToyParser.Num.number(), "123 rest")
      {:ok, 123, " rest"}

      iex> ToyParser.run(ToyParser.Num.number(), "123.45 rest")
      {:ok, 123.45, " rest"}
  """
  @spec number() :: ToyParser.parser(number)
  def number do
    ToyParser.alt(float(), integer())
  end

  # Parses a numeric sign ("+"/"-"), defaulting to "+".
  @spec sign() :: ToyParser.parser(String.t())
  defp sign do
    ToyParser.alt([
      ToyParser.map(Text.string("-"), fn _ -> "-" end),
      ToyParser.map(Text.string("+"), fn _ -> "+" end),
      ToyParser.pure("+")
    ])
  end
end
