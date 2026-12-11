defmodule ToyParser.Num do
  alias ToyParser.Text

  @spec digits() :: ToyParser.parser(binary)
  def digits do
    Text.digit()
    |> ToyParser.some()
    |> ToyParser.map(&Enum.join/1)
  end

  @spec integer() :: ToyParser.parser(integer)
  def integer do
    [sign(), digits()]
    |> ToyParser.reduce("", &<>/2)
    |> ToyParser.map(&String.to_integer/1)
  end

  @spec float() :: ToyParser.parser(float)
  def float do
    [sign(), digits(), Text.string("."), digits()]
    |> ToyParser.reduce("", &<>/2)
    |> ToyParser.map(&String.to_float/1)
  end

  @spec number() :: ToyParser.parser(number)
  def number do
    ToyParser.alt(float(), integer())
  end

  @spec sign() :: ToyParser.parser(String.t())
  defp sign do
    ToyParser.alt([Text.string("-"), Text.string("+"), ToyParser.pure("+")])
  end
end
