defmodule ToyParser.TextTest do
  use ExUnit.Case, async: true

  doctest ToyParser.Text

  alias ToyParser
  alias ToyParser.Text

  describe "string/1" do
    test "matches an exact string" do
      assert ToyParser.run(Text.string("hello"), "hello world") ==
               {:ok, "hello", " world"}
    end

    test "fails when the prefix does not match" do
      assert {:error, _, "goodbye"} =
               ToyParser.run(Text.string("hello"), "goodbye")
    end
  end

  describe "char/1" do
    test "matches a literal character" do
      assert ToyParser.run(Text.char("a"), "abc") == {:ok, "a", "bc"}
    end

    test "fails on a non-matching literal" do
      assert {:error, _, "xyz"} = ToyParser.run(Text.char("a"), "xyz")
    end

    test "matches a character satisfying a predicate" do
      parser = Text.char(&(&1 in ?a..?z))
      assert ToyParser.run(parser, "abc") == {:ok, "a", "bc"}
      assert {:error, _, "ABC"} = ToyParser.run(parser, "ABC")
    end
  end

  describe "digit/0" do
    test "matches a single digit" do
      assert ToyParser.run(Text.digit(), "5x") == {:ok, "5", "x"}
    end

    test "fails on a non-digit" do
      assert {:error, _, "x5"} = ToyParser.run(Text.digit(), "x5")
    end
  end

  describe "whitespace/0" do
    test "consumes leading whitespace" do
      assert ToyParser.run(Text.whitespace(), "   hello") == {:ok, "", "hello"}
    end

    test "consumes all whitespace up to the end of input" do
      assert ToyParser.run(Text.whitespace(), "   ") == {:ok, "", ""}
    end
  end

  describe "token/1" do
    test "wraps a parser with whitespace handling" do
      parser = Text.token(Text.string("hello"))
      assert ToyParser.run(parser, "  hello   world") == {:ok, "hello", "world"}
    end

    test "fails when the inner parser fails" do
      parser = Text.token(Text.string("hello"))
      assert {:error, _, "goodbye  "} = ToyParser.run(parser, "  goodbye  ")
    end
  end

  describe "quoted_string/0" do
    test "reads a simple quoted string" do
      assert ToyParser.run(Text.quoted_string(), ~s("test" rest)) ==
               {:ok, "test", " rest"}
    end

    test "reads an empty quoted string" do
      assert ToyParser.run(Text.quoted_string(), ~s("" rest)) ==
               {:ok, "", " rest"}
    end

    test "unescapes standard escape sequences" do
      input = ~s("a\\"b\\\\c\\/d\\b\\f\\n\\r\\t")
      expected = "a\"b\\c/d\b\f\n\r\t"
      assert ToyParser.run(Text.quoted_string(), input) == {:ok, expected, ""}
    end

    test "unescapes \\uXXXX sequences" do
      assert ToyParser.run(Text.quoted_string(), ~S("\u00e9")) == {:ok, "é", ""}
    end

    test "fails when the opening quote is missing" do
      assert ToyParser.run(Text.quoted_string(), "no quote") ==
               {:error, "expected opening quote", "no quote"}
    end

    test "fails on an unterminated string" do
      assert ToyParser.run(Text.quoted_string(), ~s("unterminated)) ==
               {:error, "unterminated string", ~s("unterminated)}
    end
  end
end
