defmodule NativeElixirPdfUtilities.MixProject do
  use Mix.Project

  def project do
    build_root =
      System.get_env("MIX_BUILD_PATH") || Path.join("_build", Atom.to_string(Mix.env()))

    application_root = Path.join([build_root, "lib", "native_elixir_pdf_utilities"])

    [
      app: :native_elixir_pdf_utilities,
      version: "1.4.0",
      elixir: "~> 1.19",
      start_permanent: Mix.env() == :prod,
      description:
        "Elixir utilities for PDF inspection, previews, comparison, merging, page transforms, stamping, forms, attachments, outlines, text extraction, and native HTML/CSS and MathML rendering.",
      deps: deps(),
      dialyzer: [
        paths: [Path.join(application_root, "ebin")]
      ],
      package: package(),
      docs: docs(),
      aliases: aliases(),
      test_ignore_filters: [~r/test\/support\//],
      test_coverage: [summary: [threshold: 100]]
    ]
  end

  def cli do
    [
      preferred_envs: [
        "test.browser_parity": :test,
        "test.performance": :test
      ]
    ]
  end

  # Run "mix help compile.app" to learn about applications.
  def application do
    [
      extra_applications: [:logger, :xmerl],
      mod: {NativeElixirPdfUtilities.Application, []}
    ]
  end

  # Run "mix help deps" to learn about dependencies.
  defp deps do
    [
      {:dialyxir, "~> 1.4", only: [:dev, :test], runtime: false},
      {:elixir_font_discovery, "~> 0.2.0"},
      {:elixir_resvg, "~> 0.51.0"},
      {:ex_doc, "~> 0.37", only: :dev, runtime: false}
    ]
  end

  defp package do
    [
      name: "native_elixir_pdf_utilities",
      files:
        ~w(lib assets priv/fonts priv/licenses priv/cmaps priv/html_to_pdf/temporal docs mix.exs README.md CONTRIBUTING.md CHANGELOG.md LICENSE),
      licenses: [
        "MIT",
        "Bitstream-Vera",
        "BSD-3-Clause",
        "OFL-1.1",
        "Unicode-3.0"
      ],
      links: %{"GitHub" => "https://github.com/Cees-Kettenis/native_elixir_pdf_utilities"}
    ]
  end

  defp docs do
    [
      main: "readme",
      assets: %{"assets" => "assets", "docs/assets" => "assets"},
      extras: [
        "README.md",
        "CHANGELOG.md",
        "CONTRIBUTING.md",
        "docs/contributing/architecture.md",
        "docs/contributing/testing.md",
        "docs/contributing/scripts.md",
        {"docs/README.md", [filename: "user-guide"]},
        "docs/licenses.md",
        "docs/diagnostics.md",
        "docs/resource-limits.md",
        "docs/image-processing.md",
        "docs/pdf-tokenizer.md",
        "docs/pdf-reader.md",
        "docs/pdf-information.md",
        "docs/pdf-validation.md",
        "docs/text-extraction.md",
        "docs/pdf-comparison.md",
        "docs/pdf-rendering.md",
        "docs/pdf-merging.md",
        "docs/pdf-page-transforms.md",
        "docs/pdf-outlines.md",
        "docs/pdf-stamping.md",
        "docs/pdf-forms.md",
        "docs/pdf-annotations.md",
        "docs/pdf-attachments.md",
        "docs/html-to-pdf-compatibility.md",
        "docs/html-to-pdf-examples.md"
      ],
      groups_for_extras: [
        Contributing: [
          "CONTRIBUTING.md",
          "docs/contributing/architecture.md",
          "docs/contributing/testing.md",
          "docs/contributing/scripts.md"
        ],
        "Reference Guides": [
          "docs/diagnostics.md",
          "docs/resource-limits.md",
          "docs/image-processing.md"
        ],
        "PDF Guides": [
          "docs/pdf-tokenizer.md",
          "docs/pdf-reader.md",
          "docs/pdf-information.md",
          "docs/pdf-validation.md",
          "docs/text-extraction.md",
          "docs/pdf-comparison.md",
          "docs/pdf-rendering.md",
          "docs/pdf-merging.md",
          "docs/pdf-page-transforms.md",
          "docs/pdf-outlines.md",
          "docs/pdf-stamping.md",
          "docs/pdf-forms.md",
          "docs/pdf-annotations.md",
          "docs/pdf-attachments.md"
        ],
        "HTML to PDF": [
          "docs/html-to-pdf-compatibility.md",
          "docs/html-to-pdf-examples.md"
        ]
      ],
      groups_for_modules: [
        "Public APIs": [
          NativeElixirPdfUtilities.Annotations,
          NativeElixirPdfUtilities.Attachments,
          NativeElixirPdfUtilities.Compare,
          NativeElixirPdfUtilities.Forms,
          NativeElixirPdfUtilities.HtmlToPdf,
          NativeElixirPdfUtilities.Info,
          NativeElixirPdfUtilities.Limits,
          NativeElixirPdfUtilities.Merge,
          NativeElixirPdfUtilities.Outlines,
          NativeElixirPdfUtilities.Render,
          NativeElixirPdfUtilities.Split,
          NativeElixirPdfUtilities.Stamp,
          NativeElixirPdfUtilities.Text,
          NativeElixirPdfUtilities.Tokenizer,
          NativeElixirPdfUtilities.Transform
        ],
        "PDF Building Blocks": [
          NativeElixirPdfUtilities.Pdf.Reader,
          NativeElixirPdfUtilities.Pdf.GlyphName,
          NativeElixirPdfUtilities.Pdf.IncrementalWriter,
          NativeElixirPdfUtilities.Diagnostics
        ],
        "HTML Rendering Pipeline": [
          NativeElixirPdfUtilities.HtmlToPdf.HtmlParser,
          NativeElixirPdfUtilities.HtmlToPdf.CssParser,
          NativeElixirPdfUtilities.HtmlToPdf.Style,
          NativeElixirPdfUtilities.HtmlToPdf.Font,
          NativeElixirPdfUtilities.HtmlToPdf.FontFallback,
          NativeElixirPdfUtilities.HtmlToPdf.Layout,
          NativeElixirPdfUtilities.HtmlToPdf.Pagination,
          NativeElixirPdfUtilities.HtmlToPdf.PageGeometry,
          NativeElixirPdfUtilities.HtmlToPdf.PageFurniture,
          NativeElixirPdfUtilities.HtmlToPdf.PdfWriter
        ],
        "Validation Pipeline": [
          NativeElixirPdfUtilities.Validators.PdfValidator,
          NativeElixirPdfUtilities.Validators.HtmlValidator,
          NativeElixirPdfUtilities.Validators.ObjectValidator,
          NativeElixirPdfUtilities.Validators.InfoValidator,
          NativeElixirPdfUtilities.Validators.MergeValidator,
          NativeElixirPdfUtilities.Validators.OutlineValidator,
          NativeElixirPdfUtilities.Validators.TextValidator,
          NativeElixirPdfUtilities.Validators.WriterValidator
        ]
      ],
      source_ref: "v1.4.0",
      source_url: "https://github.com/Cees-Kettenis/native_elixir_pdf_utilities"
    ]
  end

  defp aliases do
    [
      "test.browser_parity": "test --only browser_parity --max-cases 1",
      "test.performance": "run scripts/performance-regression.exs"
    ]
  end
end
