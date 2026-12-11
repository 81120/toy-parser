defmodule ToyParser do
  @moduledoc """
  A parser combinator library.

  A **parser** is an anonymous function that takes a binary input and returns:

      {:ok, value, rest} | {:error, reason, rest}

  where `value` is the parsed result, `reason` describes the failure, and
  `rest` is the remaining (unconsumed) input. Parsers are plain functions so
  they compose freely without any struct or behaviour ceremony.

  This module provides the fundamental building blocks for creating parsers:

    * Monadic operations (`pure/1`, `bind/2`)
    * Mapping (`map/2`)
    * Alternatives and choice (`alt/1`, `alt/2`)
    * Repetition (`many/1`, `some/1`, `sep_by/2`)
    * Sequences and combinations (`sequence/1`, `reduce/3`, `skip_left/2`,
      `skip_right/2`)
    * Recursion support (`lazy/1`)

  On top of these, `ToyParser.Text`, `ToyParser.Num`, and `ToyParser.JSON`
  build practical parsers.

  ## Example

      iex> hello = ToyParser.Text.string("hello")
      iex> ToyParser.run(hello, "hello world")
      {:ok, "hello", " world"}

      iex> parser =
      ...>   ToyParser.Text.string("hello")
      ...>   |> ToyParser.map(&String.upcase/1)
      ...>   |> ToyParser.bind(fn value -> ToyParser.pure(String.length(value)) end)
      iex> ToyParser.run(parser, "hello world")
      {:ok, 5, " world"}
  """

  @typedoc "The result of running a parser against an input."
  @type result(value) :: {:ok, value, binary} | {:error, term, binary}

  @typedoc """
  A parser: a function from binary input to a `t:result/1`.
  """
  @type parser(value) :: (binary -> result(value))

  @doc """
  Runs a parser against a binary input.

  Raises `FunctionClauseError` if `input` is not a binary.

  ## Examples

      iex> ToyParser.run(ToyParser.pure(42), "input")
      {:ok, 42, "input"}
  """
  @spec run(parser(value), binary) :: result(value) when value: var
  def run(parser, input) when is_binary(input), do: parser.(input)

  @doc """
  Creates a parser that always succeeds with `value`, consuming no input.

  ## Examples

      iex> ToyParser.run(ToyParser.pure(:ok), "rest")
      {:ok, :ok, "rest"}
  """
  @spec pure(value) :: parser(value) when value: var
  def pure(value) do
    fn input when is_binary(input) -> {:ok, value, input} end
  end

  @doc """
  Creates a parser that always fails with `reason`, consuming no input.

  ## Examples

      iex> ToyParser.run(ToyParser.fail("nope"), "rest")
      {:error, "nope", "rest"}
  """
  @spec fail(term) :: parser(any)
  def fail(reason) do
    fn input when is_binary(input) -> {:error, reason, input} end
  end

  @doc """
  Monadic bind: chains the result of one parser into a function producing
  the next parser.

  If `parser` succeeds, `next` is called with the parsed value and applied
  to the remaining input; otherwise the error propagates unchanged.

  ## Examples

      iex> parser = ToyParser.bind(ToyParser.pure(21), &ToyParser.pure(&1 * 2))
      iex> ToyParser.run(parser, "input")
      {:ok, 42, "input"}

      iex> parser = ToyParser.bind(ToyParser.fail("err"), &ToyParser.pure(&1 * 2))
      iex> ToyParser.run(parser, "input")
      {:error, "err", "input"}
  """
  @spec bind(parser(value), (value -> parser(result_value))) ::
          parser(result_value)
        when value: var, result_value: var
  def bind(parser, next) do
    fn input when is_binary(input) ->
      case run(parser, input) do
        {:ok, value, rest} -> run(next.(value), rest)
        {:error, _, _} = error -> error
      end
    end
  end

  @doc """
  Applies `fun` to the result of `parser` if it succeeds.

  ## Examples

      iex> parser = ToyParser.map(ToyParser.pure(21), &(&1 * 2))
      iex> ToyParser.run(parser, "input")
      {:ok, 42, "input"}
  """
  @spec map(parser(value), (value -> result_value)) :: parser(result_value)
        when value: var, result_value: var
  def map(parser, fun) do
    bind(parser, fn value -> pure(fun.(value)) end)
  end

  @doc """
  Tries parsers in sequence until one succeeds; the first success wins.

  An empty list fails with `"no alternatives"`.

  ## Examples

      iex> parser = ToyParser.alt([ToyParser.fail("a"), ToyParser.pure(1), ToyParser.pure(2)])
      iex> ToyParser.run(parser, "input")
      {:ok, 1, "input"}

      iex> ToyParser.run(ToyParser.alt([]), "input")
      {:error, "no alternatives", "input"}
  """
  @spec alt([parser(value)]) :: parser(value) when value: var
  def alt(parsers) when is_list(parsers) do
    case parsers do
      [] -> fail("no alternatives")
      [p] -> p
      [p | ps] -> alt(p, alt(ps))
    end
  end

  @doc """
  Tries `pa`; if it fails, tries `pb` on the same input.

  ## Examples

      iex> parser = ToyParser.alt(ToyParser.fail("a"), ToyParser.pure(2))
      iex> ToyParser.run(parser, "input")
      {:ok, 2, "input"}
  """
  @spec alt(parser(value), parser(value)) :: parser(value) when value: var
  def alt(pa, pb) do
    fn input when is_binary(input) ->
      case run(pa, input) do
        {:ok, _, _} = ok -> ok
        {:error, _, _} -> run(pb, input)
      end
    end
  end

  @doc """
  Parses zero or more occurrences of `parser`, always succeeding with the
  list of parsed values (possibly empty).

  A parser that succeeds without consuming input is accepted once and the
  repetition stops, preventing infinite loops on zero-width parsers.

  ## Examples

      iex> a = fn <<?a, rest::binary>> -> {:ok, ?a, rest}
      ...>          input -> {:error, "expected 'a'", input} end
      iex> ToyParser.run(ToyParser.many(a), "aaa rest")
      {:ok, [97, 97, 97], " rest"}
      iex> ToyParser.run(ToyParser.many(a), "rest")
      {:ok, [], "rest"}
  """
  @spec many(parser(value)) :: parser([value]) when value: var
  def many(parser) do
    fn input when is_binary(input) ->
      case run(parser, input) do
        {:ok, value, ^input} ->
          {:ok, [value], input}

        {:ok, value, rest} ->
          case run(many(parser), rest) do
            {:ok, values, final_rest} -> {:ok, [value | values], final_rest}
          end

        {:error, _, _} ->
          {:ok, [], input}
      end
    end
  end

  @doc """
  Parses one or more occurrences of `parser`, failing with
  `"expected at least one"` when the first attempt fails.

  As with `many/1`, a zero-width success is accepted once and the
  repetition stops.

  ## Examples

      iex> a = fn <<?a, rest::binary>> -> {:ok, ?a, rest}
      ...>          input -> {:error, "expected 'a'", input} end
      iex> ToyParser.run(ToyParser.some(a), "aaa rest")
      {:ok, [97, 97, 97], " rest"}
      iex> ToyParser.run(ToyParser.some(a), "rest")
      {:error, "expected at least one", "rest"}
      iex> ToyParser.run(ToyParser.some(ToyParser.pure(1)), "input")
      {:ok, [1], "input"}
  """
  @spec some(parser(value)) :: parser([value]) when value: var
  def some(parser) do
    fn input when is_binary(input) ->
      case run(parser, input) do
        {:ok, value, ^input} ->
          {:ok, [value], input}

        {:ok, value, rest} ->
          case run(many(parser), rest) do
            {:ok, values, final_rest} -> {:ok, [value | values], final_rest}
          end

        {:error, _, _} ->
          {:error, "expected at least one", input}
      end
    end
  end

  @doc """
  Parses one or more occurrences of `parser` separated by `sep`,
  failing with `"expected at least one"` when the first attempt fails.

  ## Examples

      iex> a = fn <<?a, rest::binary>> -> {:ok, ?a, rest}
      ...>          input -> {:error, "expected 'a'", input} end
      iex> comma = ToyParser.Text.string(",")
      iex> parser = ToyParser.sep_by(a, comma)
      iex> ToyParser.run(parser, "a,a,a rest")
      {:ok, [97, 97, 97], " rest"}
      iex> ToyParser.run(parser, "rest")
      {:error, "expected at least one", "rest"}
  """
  @spec sep_by(parser(value), parser(any)) :: parser([value]) when value: var
  def sep_by(parser, sep) do
    fn input when is_binary(input) ->
      case run(parser, input) do
        {:ok, value, rest} ->
          case run(many(skip_left(sep, parser)), rest) do
            {:ok, values, final_rest} -> {:ok, [value | values], final_rest}
          end

        {:error, _, _} ->
          {:error, "expected at least one", input}
      end
    end
  end

  @doc """
  Runs `pa` then `pb`, keeping only `pb`'s result.

  ## Examples

      iex> parser = ToyParser.skip_left(ToyParser.pure(1), ToyParser.pure(2))
      iex> ToyParser.run(parser, "input")
      {:ok, 2, "input"}
  """
  @spec skip_left(parser(any), parser(value)) :: parser(value) when value: var
  def skip_left(pa, pb) do
    bind(pa, fn _ -> pb end)
  end

  @doc """
  Runs `pa` then `pb`, keeping only `pa`'s result.

  ## Examples

      iex> parser = ToyParser.skip_right(ToyParser.pure(1), ToyParser.pure(2))
      iex> ToyParser.run(parser, "input")
      {:ok, 1, "input"}
  """
  @spec skip_right(parser(value), parser(any)) :: parser(value) when value: var
  def skip_right(pa, pb) do
    bind(pa, fn value -> skip_left(pb, pure(value)) end)
  end

  @doc """
  Runs all parsers in sequence, collecting their values **in order**.

  An empty list succeeds with `[]`.

  ## Examples

      iex> parser = ToyParser.sequence([ToyParser.pure(1), ToyParser.pure(2), ToyParser.pure(3)])
      iex> ToyParser.run(parser, "input")
      {:ok, [1, 2, 3], "input"}

      iex> ToyParser.run(ToyParser.sequence([]), "input")
      {:ok, [], "input"}
  """
  @spec sequence([parser(value)]) :: parser([value]) when value: var
  def sequence(parsers) when is_list(parsers) do
    fn input when is_binary(input) ->
      do_sequence(parsers, [], input)
    end
  end

  defp do_sequence([], acc, rest), do: {:ok, Enum.reverse(acc), rest}

  defp do_sequence([p | ps], acc, input) do
    case run(p, input) do
      {:ok, value, rest} -> do_sequence(ps, [value | acc], rest)
      {:error, _, _} = error -> error
    end
  end

  @doc """
  Runs all parsers in sequence, reducing their values into `acc` with `fun`.

  ## Examples

      iex> parser = ToyParser.reduce([ToyParser.pure(1), ToyParser.pure(2), ToyParser.pure(3)], 0, &+/2)
      iex> ToyParser.run(parser, "input")
      {:ok, 6, "input"}
  """
  @spec reduce([parser(value)], acc, (acc, value -> acc)) :: parser(acc)
        when value: var, acc: var
  def reduce(parsers, acc, fun) when is_list(parsers) do
    fn input when is_binary(input) ->
      do_reduce(parsers, acc, fun, input)
    end
  end

  defp do_reduce([], acc, _fun, rest), do: {:ok, acc, rest}

  defp do_reduce([p | ps], acc, fun, input) do
    case run(p, input) do
      {:ok, value, rest} -> do_reduce(ps, fun.(acc, value), fun, rest)
      {:error, _, _} = error -> error
    end
  end

  @doc """
  Defers the construction of a parser until it is run.

  Essential for recursive parser definitions, where referring to the parser
  directly would loop forever at build time.

  ## Examples

      iex> parser = ToyParser.lazy(fn -> ToyParser.pure(42) end)
      iex> ToyParser.run(parser, "input")
      {:ok, 42, "input"}
  """
  @spec lazy((-> parser(value))) :: parser(value) when value: var
  def lazy(thunk) do
    fn input when is_binary(input) ->
      run(thunk.(), input)
    end
  end
end
