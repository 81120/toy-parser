defmodule ToyParserTest do
  use ExUnit.Case, async: true

  doctest ToyParser

  alias ToyParser

  describe "run/2" do
    test "executes the parser against a binary input" do
      assert ToyParser.run(ToyParser.pure(42), "input") == {:ok, 42, "input"}
    end
  end

  describe "pure/1" do
    test "always succeeds without consuming input" do
      assert ToyParser.run(ToyParser.pure(42), "input") == {:ok, 42, "input"}
    end
  end

  describe "fail/1" do
    test "always fails without consuming input" do
      assert ToyParser.run(ToyParser.fail("error message"), "input") ==
               {:error, "error message", "input"}
    end
  end

  describe "bind/2" do
    test "chains the result of one parser into the next" do
      parser = ToyParser.bind(ToyParser.pure(42), &ToyParser.pure(&1 * 2))
      assert ToyParser.run(parser, "input") == {:ok, 84, "input"}
    end

    test "propagates errors" do
      parser = ToyParser.bind(ToyParser.fail("err"), &ToyParser.pure(&1))
      assert ToyParser.run(parser, "input") == {:error, "err", "input"}
    end
  end

  describe "map/2" do
    test "transforms a successful result" do
      parser = ToyParser.map(ToyParser.pure(42), &(&1 * 2))
      assert ToyParser.run(parser, "input") == {:ok, 84, "input"}
    end
  end

  describe "alt/1 and alt/2" do
    test "fails on an empty list of alternatives" do
      assert ToyParser.run(ToyParser.alt([]), "input") ==
               {:error, "no alternatives", "input"}
    end

    test "returns the first successful alternative" do
      parser =
        ToyParser.alt([
          ToyParser.fail("first error"),
          ToyParser.pure(42),
          ToyParser.pure(84)
        ])

      assert ToyParser.run(parser, "input") == {:ok, 42, "input"}
    end

    test "fails when all alternatives fail" do
      parser =
        ToyParser.alt([
          ToyParser.fail("first error"),
          ToyParser.fail("second error")
        ])

      assert {:error, _, "input"} = ToyParser.run(parser, "input")
    end

    test "two-argument form tries the second on failure" do
      parser = ToyParser.alt(ToyParser.fail("a"), ToyParser.pure(2))
      assert ToyParser.run(parser, "input") == {:ok, 2, "input"}
    end
  end

  describe "many/1" do
    setup do
      a = fn
        <<?a, rest::binary>> -> {:ok, ?a, rest}
        input -> {:error, "expected 'a'", input}
      end

      %{a: a}
    end

    test "collects all matches", %{a: a} do
      assert ToyParser.run(ToyParser.many(a), "aaa rest") ==
               {:ok, [97, 97, 97], " rest"}
    end

    test "succeeds with an empty list when nothing matches", %{a: a} do
      assert ToyParser.run(ToyParser.many(a), "rest") == {:ok, [], "rest"}
    end

    test "accepts a zero-width parser once instead of looping" do
      assert ToyParser.run(ToyParser.many(ToyParser.pure(1)), "input") ==
               {:ok, [1], "input"}
    end
  end

  describe "some/1" do
    setup do
      a = fn
        <<?a, rest::binary>> -> {:ok, ?a, rest}
        input -> {:error, "expected 'a'", input}
      end

      %{a: a}
    end

    test "requires at least one match", %{a: a} do
      assert ToyParser.run(ToyParser.some(a), "aaa rest") ==
               {:ok, [97, 97, 97], " rest"}
    end

    test "fails when nothing matches", %{a: a} do
      assert ToyParser.run(ToyParser.some(a), "rest") ==
               {:error, "expected at least one", "rest"}
    end

    test "accepts a zero-width parser once instead of looping" do
      assert ToyParser.run(ToyParser.some(ToyParser.pure(1)), "input") ==
               {:ok, [1], "input"}
    end
  end

  describe "sep_by/2" do
    test "collects values separated by the separator" do
      a = fn
        <<?a, rest::binary>> -> {:ok, ?a, rest}
        input -> {:error, "expected 'a'", input}
      end

      parser = ToyParser.sep_by(a, ToyParser.Text.string(","))
      assert ToyParser.run(parser, "a,a rest") == {:ok, [97, 97], " rest"}
    end

    test "fails when the first value does not match" do
      parser =
        ToyParser.sep_by(ToyParser.fail("nope"), ToyParser.Text.string(","))

      assert ToyParser.run(parser, "input") ==
               {:error, "expected at least one", "input"}
    end
  end

  describe "skip_left/2 and skip_right/2" do
    test "skip_left keeps the right result" do
      parser = ToyParser.skip_left(ToyParser.pure(1), ToyParser.pure(2))
      assert ToyParser.run(parser, "input") == {:ok, 2, "input"}
    end

    test "skip_right keeps the left result" do
      parser = ToyParser.skip_right(ToyParser.pure(1), ToyParser.pure(2))
      assert ToyParser.run(parser, "input") == {:ok, 1, "input"}
    end
  end

  describe "sequence/1" do
    test "collects all values in order" do
      parser =
        ToyParser.sequence([
          ToyParser.pure(1),
          ToyParser.pure(2),
          ToyParser.pure(3)
        ])

      assert ToyParser.run(parser, "input") == {:ok, [1, 2, 3], "input"}
    end

    test "succeeds with an empty list for no parsers" do
      assert ToyParser.run(ToyParser.sequence([]), "input") ==
               {:ok, [], "input"}
    end
  end

  describe "reduce/3" do
    test "reduces all values into the accumulator" do
      parser =
        ToyParser.reduce(
          [ToyParser.pure(1), ToyParser.pure(2), ToyParser.pure(3)],
          0,
          &+/2
        )

      assert ToyParser.run(parser, "input") == {:ok, 6, "input"}
    end
  end

  describe "lazy/1" do
    test "defers parser construction until run" do
      parser = ToyParser.lazy(fn -> ToyParser.pure(42) end)
      assert ToyParser.run(parser, "input") == {:ok, 42, "input"}
    end
  end
end
