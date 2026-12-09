# Build this Erlang library with Mix, so an Elixir project can depend on it:
#
#     {:sereal, path: "path/to/Sereal/Erlang/Sereal"}
#
# The NIFs are compiled by the task below with the system C compiler; no
# Hex packages or rebar plugins are needed. The C sources include headers
# and compressors from Perl/shared in the same Sereal checkout, so depend on
# a full checkout, not a sparse one.
defmodule Sereal.MixProject do
  use Mix.Project

  def project do
    [
      app: :sereal,
      version: "7.11.0",
      language: :erlang,
      erlc_paths: ["src", "decoder/src", "encoder/src"],
      erlc_options: [:debug_info],
      compilers: [:sereal_nif] ++ Mix.compilers()
    ]
  end

  def application do
    [extra_applications: [:kernel, :stdlib]]
  end
end

defmodule Mix.Tasks.Compile.SerealNif do
  @moduledoc "Builds priv/decoder.so and priv/encoder.so."
  use Mix.Task.Compiler

  @libraries ~w(decoder encoder)

  @impl true
  def run(_args) do
    priv = Path.join(Mix.Project.app_path(), "priv")
    File.mkdir_p!(priv)
    erts = Path.join([:code.root_dir(), "erts-#{:erlang.system_info(:version)}", "include"])
    cc = System.get_env("CC", "cc")

    Enum.each(@libraries, fn nif ->
      sources = Path.wildcard("#{nif}/c_src/*.c")
      out = Path.join(priv, "#{nif}.so")

      if stale?(out, sources ++ Path.wildcard("#{nif}/c_src/*.h") ++ Path.wildcard("shared/*")) do
        args =
          ~w(-shared -fPIC -O3 -fno-strict-aliasing -DSEREAL_MAP_SUPPORT=1) ++
            ["-I#{erts}", "-I#{nif}/c_src"] ++
            sources ++ ["-o", out] ++ link_flags()

        case System.cmd(cc, args, stderr_to_stdout: true) do
          {_, 0} -> Mix.shell().info("Compiled #{out}")
          {output, _} -> Mix.raise("Building #{out} failed:\n" <> output)
        end
      end
    end)

    :ok
  end

  defp link_flags do
    case :os.type() do
      {:unix, :darwin} -> ~w(-undefined dynamic_lookup)
      _ -> []
    end
  end

  defp stale?(target, sources) do
    case File.stat(target) do
      {:ok, %{mtime: built}} -> Enum.any?(sources, &(File.stat!(&1).mtime > built))
      _ -> true
    end
  end
end
