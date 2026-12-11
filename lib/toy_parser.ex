defmodule ToyParser do
  @type result(value) :: {:ok, value, binary} | {:error, term, binary}

  @type parser(value) :: (binary -> result(value))

  @spec run(parser(value), binary) :: result(value) when value: var
  def run(parser, input) when is_binary(input), do: parser.(input)

  @spec pure(value) :: parser(value) when value: var
  def pure(value) do
    fn input when is_binary(input) -> {:ok, value, input} end
  end

  @spec fail(term) :: parser(any)
  def fail(reason) do
    fn input when is_binary(input) -> {:error, reason, input} end
  end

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

  @spec map(parser(value), (value -> result_value)) :: parser(result_value)
        when value: var, result_value: var
  def map(parser, fun) do
    bind(parser, fn value -> pure(fun.(value)) end)
  end

  @spec alt([parser(value)]) :: parser(value) when value: var
  def alt(parsers) when is_list(parsers) do
    case parsers do
      [] -> fail("no alternatives")
      [p] -> p
      [p | ps] -> alt(p, alt(ps))
    end
  end

  @spec alt(parser(value), parser(value)) :: parser(value) when value: var
  def alt(pa, pb) do
    fn input when is_binary(input) ->
      case run(pa, input) do
        {:ok, _, _} = ok -> ok
        {:error, _, _} -> run(pb, input)
      end
    end
  end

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

  @spec skip_left(parser(any), parser(value)) :: parser(value) when value: var
  def skip_left(pa, pb) do
    bind(pa, fn _ -> pb end)
  end

  @spec skip_right(parser(value), parser(any)) :: parser(value) when value: var
  def skip_right(pa, pb) do
    bind(pa, fn value -> skip_left(pb, pure(value)) end)
  end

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

  @spec lazy((-> parser(value))) :: parser(value) when value: var
  def lazy(thunk) do
    fn input when is_binary(input) ->
      run(thunk.(), input)
    end
  end
end
