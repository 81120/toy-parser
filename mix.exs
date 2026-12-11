defmodule ToyParser.MixProject do
  use Mix.Project

  def project do
    [
      app: :toy_parser,
      version: "0.1.0",
      elixir: "~> 1.15",
      start_permanent: Mix.env() == :prod,
      deps: deps(),
      docs: docs(),
      package: package(),
      description: description()
    ]
  end

  # Run "mix help compile.app" to learn about applications.
  def application do
    [
      extra_applications: [:logger]
    ]
  end

  # Run "mix help deps" to learn about dependencies.
  defp deps do
    [
      {:ex_doc, "~> 0.34", only: :dev, runtime: false}
    ]
  end

  defp docs do
    [
      main: "ToyParser",
      extras: ["docs/guide.md"],
      source_url_pattern:
        "https://github.com/81120/toy-parser/blob/main/%{path}#L%{line}"
    ]
  end

  defp package do
    [
      name: "toy_parser",
      licenses: ["MIT"],
      links: %{"GitHub" => "https://github.com/81120/toy-parser"}
    ]
  end

  defp description do
    "A parser combinator library featuring composable parsers for building complex parsers from simple ones."
  end
end
