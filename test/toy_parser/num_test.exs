defmodule ToyParser.NumTest do
  use ExUnit.Case, async: true

  doctest ToyParser.Num

  alias ToyParser
  alias ToyParser.Num

  describe "digits/0" do
    test "reads consecutive digits" do
      assert ToyParser.run(Num.digits(), "123 rest") == {:ok, "123", " rest"}
    end

    test "fails when no digits are present" do
      assert {:error, _, _} = ToyParser.run(Num.digits(), "abc")
    end
  end

  describe "integer/0" do
    test "parses a positive integer" do
      assert ToyParser.run(Num.integer(), "123 rest") == {:ok, 123, " rest"}
    end

    test "parses a negative integer" do
      assert ToyParser.run(Num.integer(), "-123 rest") == {:ok, -123, " rest"}
    end

    test "parses an explicitly signed integer" do
      assert ToyParser.run(Num.integer(), "+123 rest") == {:ok, 123, " rest"}
    end

    test "fails on non-numeric input" do
      assert {:error, _, _} = ToyParser.run(Num.integer(), "abc")
    end
  end

  describe "float/0" do
    test "parses a positive float" do
      assert ToyParser.run(Num.float(), "123.45 rest") == {:ok, 123.45, " rest"}
    end

    test "parses a negative float" do
      assert ToyParser.run(Num.float(), "-123.45 rest") ==
               {:ok, -123.45, " rest"}
    end

    test "fails when the fractional part is missing" do
      assert {:error, _, _} = ToyParser.run(Num.float(), "123")
    end
  end

  describe "number/0" do
    test "parses an integer" do
      assert ToyParser.run(Num.number(), "123 rest") == {:ok, 123, " rest"}
    end

    test "parses a float" do
      assert ToyParser.run(Num.number(), "123.45 rest") ==
               {:ok, 123.45, " rest"}
    end
  end
end
