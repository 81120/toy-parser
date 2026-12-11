defmodule ToyParser.Text do
  alias ToyParser

  @spec string(binary) :: ToyParser.parser(binary)
  def string(expected) when is_binary(expected) do
    len = byte_size(expected)

    fn input when is_binary(input) ->
      case input do
        <<prefix::binary-size(^len), rest::binary>> when prefix == expected ->
          {:ok, expected, rest}

        _ ->
          {:error, ~s(expected "#{expected}"), input}
      end
    end
  end

  @spec char(binary | (integer -> boolean)) :: ToyParser.parser(binary)
  def char(matcher)

  def char(<<codepoint::utf8>> = literal) when is_binary(literal) do
    fn
      <<c::utf8, rest::binary>> when c == codepoint ->
        {:ok, literal, rest}

      input when is_binary(input) ->
        {:error, "expected character matching", input}
    end
  end

  def char(pred) when is_function(pred, 1) do
    fn
      <<c::utf8, rest::binary>> ->
        if pred.(c) do
          {:ok, <<c::utf8>>, rest}
        else
          {:error, "expected character matching", <<c::utf8>> <> rest}
        end

      input when is_binary(input) ->
        {:error, "expected character matching", input}
    end
  end

  @spec digit() :: ToyParser.parser(binary)
  def digit do
    fn
      <<c, rest::binary>> when c in ?0..?9 ->
        {:ok, <<c>>, rest}

      input when is_binary(input) ->
        {:error, "expected digit", input}
    end
  end

  @spec whitespace() :: ToyParser.parser(binary)
  def whitespace do
    fn input when is_binary(input) ->
      {:ok, "", trim_leading_whitespace(input)}
    end
  end

  defp trim_leading_whitespace(<<c, rest::binary>>)
       when c in [?\s, ?\t, ?\r, ?\n],
       do: trim_leading_whitespace(rest)

  defp trim_leading_whitespace(input), do: input

  @spec token(ToyParser.parser(value)) :: ToyParser.parser(value)
        when value: var
  def token(parser) do
    ToyParser.skip_left(
      whitespace(),
      ToyParser.skip_right(parser, whitespace())
    )
  end

  @spec quoted_string() :: ToyParser.parser(binary)
  def quoted_string do
    fn input when is_binary(input) ->
      case input do
        <<?", rest::binary>> ->
          case read_escaped(rest, <<>>) do
            {:ok, value, remaining} -> {:ok, value, remaining}
            {:error, reason, _rest} -> {:error, reason, input}
          end

        _ ->
          {:error, "expected opening quote", input}
      end
    end
  end

  defp read_escaped(<<?", rest::binary>>, acc), do: {:ok, acc, rest}

  defp read_escaped(<<?\\, ?\", rest::binary>>, acc),
    do: read_escaped(rest, <<acc::binary, ?">>)

  defp read_escaped(<<?\\, ?\\, rest::binary>>, acc),
    do: read_escaped(rest, <<acc::binary, ?\\>>)

  defp read_escaped(<<?\\, ?/, rest::binary>>, acc),
    do: read_escaped(rest, <<acc::binary, ?/>>)

  defp read_escaped(<<?\\, ?b, rest::binary>>, acc),
    do: read_escaped(rest, <<acc::binary, ?\b>>)

  defp read_escaped(<<?\\, ?f, rest::binary>>, acc),
    do: read_escaped(rest, <<acc::binary, ?\f>>)

  defp read_escaped(<<?\\, ?n, rest::binary>>, acc),
    do: read_escaped(rest, <<acc::binary, ?\n>>)

  defp read_escaped(<<?\\, ?r, rest::binary>>, acc),
    do: read_escaped(rest, <<acc::binary, ?\r>>)

  defp read_escaped(<<?\\, ?t, rest::binary>>, acc),
    do: read_escaped(rest, <<acc::binary, ?\t>>)

  defp read_escaped(<<?\\, ?u, hex::binary-size(4), rest::binary>>, acc) do
    case Integer.parse(hex, 16) do
      {codepoint, ""} -> read_escaped(rest, <<acc::binary, codepoint::utf8>>)
      :error -> {:error, "invalid \\u escape", <<?\\, ?u>> <> hex <> rest}
    end
  end

  defp read_escaped(<<c, rest::binary>>, acc) do
    read_escaped(rest, <<acc::binary, c>>)
  end

  defp read_escaped(input, _acc) when is_binary(input) do
    {:error, "unterminated string", input}
  end
end
