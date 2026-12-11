defmodule ToyParser.JSONTest do
  use ExUnit.Case, async: true

  doctest ToyParser.JSON

  alias ToyParser
  alias ToyParser.JSON

  describe "atomic value parsers" do
    test "null/0" do
      assert ToyParser.run(JSON.null(), "null rest") == {:ok, nil, "rest"}
    end

    test "true_literal/0" do
      assert ToyParser.run(JSON.true_literal(), "true rest") ==
               {:ok, true, "rest"}
    end

    test "false_literal/0" do
      assert ToyParser.run(JSON.false_literal(), "false rest") ==
               {:ok, false, "rest"}
    end

    test "boolean/0" do
      assert ToyParser.run(JSON.boolean(), "true rest") == {:ok, true, "rest"}
    end

    test "number/0" do
      assert ToyParser.run(JSON.number(), "123.45 rest") ==
               {:ok, 123.45, "rest"}
    end

    test "string/0" do
      assert ToyParser.run(JSON.string(), ~s("test" rest)) ==
               {:ok, "test", "rest"}
    end

    test "string/0 unescapes escape sequences" do
      assert ToyParser.run(JSON.string(), ~S("a\"b" rest)) ==
               {:ok, ~s(a"b), "rest"}
    end
  end

  describe "array/0" do
    test "parses an empty array" do
      assert ToyParser.run(JSON.array(), "[] rest") == {:ok, [], "rest"}
    end

    test "parses a simple array" do
      assert ToyParser.run(JSON.array(), "[1,2] rest") == {:ok, [1, 2], "rest"}
    end

    test "parses a whitespace-padded array" do
      assert ToyParser.run(JSON.array(), "[ 1 , 2 ] rest") ==
               {:ok, [1, 2], "rest"}
    end
  end

  describe "object/0" do
    test "parses an empty object" do
      assert ToyParser.run(JSON.object(), "{} rest") == {:ok, %{}, "rest"}
    end

    test "parses a simple object" do
      assert ToyParser.run(JSON.object(), ~s({"key": 42} rest)) ==
               {:ok, %{"key" => 42}, "rest"}
    end

    test "collapses duplicate keys, last one wins" do
      assert ToyParser.run(JSON.object(), ~s({"a": 1, "a": 2})) ==
               {:ok, %{"a" => 2}, ""}
    end
  end

  describe "nested documents" do
    test "parses a deeply nested structure" do
      input = """
      {
          "name": "test",
          "values": [1, 2, 3],
          "nested": {
              "key": true,
              "array": [null, false]
          }
      }
      """

      assert {:ok,
              %{
                "name" => "test",
                "values" => [1, 2, 3],
                "nested" => %{"key" => true, "array" => [nil, false]}
              }, ""} = JSON.parse(input)
    end

    test "decodes the bundled package.json fixture" do
      fixture = File.read!("test/fixtures/package.json")

      assert {:ok,
              %{
                "name" => "parsec",
                "version" => "1.0.0",
                "main" => "index.js",
                "scripts" => %{
                  "build" => "tsc",
                  "dev" => "node ./dist/index.js"
                },
                "functions" => [%{"name" => "parse"} | _]
              }} = JSON.decode(fixture)
    end
  end

  describe "decode/1" do
    test "decodes a complete document with trailing whitespace" do
      assert JSON.decode(~s({"key": 42}   )) == {:ok, %{"key" => 42}}
    end

    test "rejects trailing garbage" do
      assert JSON.decode(~s({"key": 42} oops)) ==
               {:error, ~s(unexpected trailing input: "oops"), "oops"}
    end

    test "rejects invalid documents" do
      assert {:error, _, "not json"} = JSON.decode("not json")
    end
  end

  describe "parse!/1" do
    test "returns the decoded document" do
      assert JSON.parse!(~s({"key": 42})) == %{"key" => 42}
    end

    test "raises on invalid input" do
      assert_raise ToyParser.JSON.ParseError, ~r/expected/, fn ->
        JSON.parse!("not json")
      end
    end

    test "raises on trailing garbage" do
      assert_raise ToyParser.JSON.ParseError,
                   ~r/unexpected trailing input/,
                   fn ->
                     JSON.parse!(~s({"key": 42} oops))
                   end
    end
  end
end
