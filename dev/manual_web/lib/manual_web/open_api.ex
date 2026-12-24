defmodule ManualWeb.OpenApi do
  @moduledoc """
  OpenAPI description for the local manual-check endpoints.
  """

  @metadata_fields ~w(title author subject keywords producer creation_date modification_date)

  @doc "Returns the OpenAPI 3.1 document for the manual app."
  @spec document() :: map()
  def document do
    %{
      "openapi" => "3.1.0",
      "info" => %{
        "title" => "Native Elixir PDF Utilities manual checks",
        "version" => to_string(Application.spec(:native_elixir_pdf_utilities, :vsn)),
        "description" => "Local-only endpoints for manually checking the library."
      },
      "servers" => [%{"url" => "http://127.0.0.1:4001"}],
      "paths" => %{
        "/" => %{
          "get" => response_operation("Open the manual testing interface", "text/html")
        },
        "/assets/{path}" => %{
          "get" =>
            response_operation("Load playground styles, scripts and preview resources", "*/*")
            |> Map.put("parameters", [
              %{
                "name" => "path",
                "in" => "path",
                "required" => true,
                "schema" => %{"type" => "string"}
              }
            ])
        },
        "/brand-banner.svg" => %{
          "get" => response_operation("Read the README brand banner", "image/svg+xml")
        },
        "/favicon.ico" => %{
          "get" => response_operation("Read the application icon", "image/x-icon")
        },
        "/openapi.json" => %{
          "get" => response_operation("Read this OpenAPI document", "application/json")
        },
        "/forms" => %{
          "post" =>
            upload_operation("Inspect AcroForm fields", pdf_properties(), ["pdf"], "text/html")
        },
        "/forms/fill" => %{
          "post" =>
            upload_operation(
              "Fill AcroForm fields",
              pdf_properties(%{
                "values" => %{"type" => "string", "description" => "Field value JSON object"},
                "flatten" => %{"type" => "string", "enum" => ["true", "false"]},
                "disposition" => disposition_schema()
              }),
              ["pdf", "values"],
              "application/pdf"
            )
        },
        "/forms/flatten" => %{
          "post" =>
            upload_operation(
              "Flatten AcroForm fields",
              pdf_properties(%{
                "fields" => %{
                  "type" => "string",
                  "description" => "JSON array of names; empty means all"
                },
                "disposition" => disposition_schema()
              }),
              ["pdf"],
              "application/pdf"
            )
        },
        "/attachments" => %{
          "post" =>
            upload_operation("List embedded files", pdf_properties(), ["pdf"], "text/html")
        },
        "/attachments/embed" => %{
          "post" =>
            upload_operation(
              "Embed an approved file",
              pdf_properties(%{
                "attachment" => %{"type" => "string", "format" => "binary"},
                "description" => %{"type" => "string"},
                "disposition" => disposition_schema()
              }),
              ["pdf", "attachment"],
              "application/pdf"
            )
        },
        "/merge" => %{
          "post" =>
            upload_operation(
              "Merge two or more uploaded PDFs",
              %{
                "pdfs[]" => %{
                  "type" => "array",
                  "minItems" => 2,
                  "items" => %{"type" => "string", "format" => "binary"}
                },
                "disposition" => disposition_schema()
              },
              ["pdfs[]"],
              "application/pdf"
            )
        },
        "/stamp/text" => %{
          "post" =>
            upload_operation(
              "Add text to selected PDF pages",
              stamp_text_properties(%{"text" => %{"type" => "string"}}),
              ["pdf", "text"],
              "application/pdf"
            )
        },
        "/stamp/watermark" => %{
          "post" =>
            upload_operation(
              "Add a diagonal text watermark",
              stamp_text_properties(%{"text" => %{"type" => "string"}}),
              ["pdf", "text"],
              "application/pdf"
            )
        },
        "/stamp/page-numbers" => %{
          "post" =>
            upload_operation(
              "Add formatted page numbers",
              stamp_text_properties(%{
                "format" => %{"type" => "string", "default" => "Page {{page}} of {{pages}}"},
                "numbering" => %{
                  "type" => "string",
                  "enum" => ["document", "selection"]
                }
              }),
              ["pdf"],
              "application/pdf"
            )
        },
        "/stamp/overlay" => %{
          "post" =>
            upload_operation(
              "Place artwork from another PDF over selected pages",
              pdf_properties(%{
                "overlay_pdf" => %{"type" => "string", "format" => "binary"},
                "pages" => %{"type" => "string", "examples" => ["1,3-5"]},
                "overlay_mode" => %{"type" => "string", "enum" => ["repeat", "match"]},
                "overlay_page" => %{"type" => "integer", "minimum" => 1},
                "fit" => %{
                  "type" => "string",
                  "enum" => ["exact", "contain", "cover", "stretch"]
                },
                "opacity" => %{"type" => "number", "minimum" => 0, "maximum" => 1},
                "disposition" => disposition_schema()
              }),
              ["pdf", "overlay_pdf"],
              "application/pdf"
            )
        },
        "/transform/pick" => %{
          "post" =>
            upload_operation(
              "Pick or reorder PDF pages",
              pdf_properties(%{
                "pages" => %{"type" => "string", "examples" => ["3,1-2"]},
                "disposition" => disposition_schema()
              }),
              ["pdf", "pages"],
              "application/pdf"
            )
        },
        "/transform/delete" => %{
          "post" =>
            upload_operation(
              "Delete selected PDF pages",
              pdf_properties(%{
                "pages" => %{"type" => "string", "examples" => ["2,4-5"]},
                "disposition" => disposition_schema()
              }),
              ["pdf"],
              "application/pdf"
            )
        },
        "/transform/rotate" => %{
          "post" =>
            upload_operation(
              "Rotate all or selected PDF pages",
              pdf_properties(%{
                "degrees" => %{"type" => "integer", "multipleOf" => 90},
                "pages" => %{"type" => "string", "examples" => ["1,3-5"]},
                "disposition" => disposition_schema()
              }),
              ["pdf", "degrees"],
              "application/pdf"
            )
        },
        "/split/by-page" => %{
          "post" =>
            upload_operation(
              "Split every page into a separate PDF ZIP entry",
              pdf_properties(),
              ["pdf"],
              "application/zip"
            )
        },
        "/split/by-ranges" => %{
          "post" =>
            upload_operation(
              "Split page ranges into separate PDF ZIP entries",
              pdf_properties(%{
                "ranges" => %{"type" => "string", "examples" => ["1-3,8-10"]}
              }),
              ["pdf", "ranges"],
              "application/zip"
            )
        },
        "/split/after-page" => %{
          "post" =>
            upload_operation(
              "Split a PDF into two PDF ZIP entries",
              pdf_properties(%{"page" => %{"type" => "integer", "minimum" => 1}}),
              ["pdf", "page"],
              "application/zip"
            )
        },
        "/pdf-to-png" => %{
          "post" =>
            upload_operation(
              "Render a PNG preview or download all pages as a ZIP of PNGs",
              pdf_properties(%{
                "output" => %{
                  "type" => "string",
                  "enum" => ~w(page pages region thumbnail contact_sheet),
                  "default" => "page"
                },
                "page" => %{"type" => "integer", "minimum" => 1, "default" => 1},
                "dpi" => %{"type" => "integer", "minimum" => 1, "default" => 144},
                "left" => %{"type" => "number", "minimum" => 0},
                "top" => %{"type" => "number", "minimum" => 0},
                "right" => %{"type" => "number", "minimum" => 0},
                "bottom" => %{"type" => "number", "minimum" => 0},
                "width" => %{
                  "type" => "integer",
                  "minimum" => 1,
                  "description" =>
                    "PNG width in pixels. Defaults to 200 for thumbnails and 1200 for sheets."
                },
                "columns" => %{"type" => "integer", "minimum" => 1, "default" => 4},
                "pages" => %{"type" => "string", "examples" => ["1,3-5"]},
                "annotations" => %{
                  "type" => "string",
                  "enum" => ["true", "false"],
                  "default" => "true"
                },
                "password" => %{"type" => "string", "format" => "password"},
                "disposition" => disposition_schema()
              }),
              ["pdf"],
              "image/png"
            )
            |> Map.put(
              "description",
              "Set `output=pages` for a ZIP attachment with one numbered PNG per page in document order. Set DPI for full pages and regions. Region edges use points from the top left of the rotated page. For contact sheets, set columns and optionally select pages. Thumbnails and sheets accept a pixel width. All outputs are unencrypted."
            )
            |> put_in(["requestBody", "content", "multipart/form-data", "schema", "if"], %{
              "required" => ["output"],
              "properties" => %{"output" => %{"const" => "region"}}
            })
            |> put_in(["requestBody", "content", "multipart/form-data", "schema", "then"], %{
              "required" => ~w(left top right bottom)
            })
            |> put_in(["responses", "200", "content", "image/png", "schema", "format"], "binary")
            |> put_in(["responses", "200", "content", "application/zip"], %{
              "schema" => %{"type" => "string", "format" => "binary"}
            })
            |> put_in(["responses", "422"], %{
              "description" => "Invalid upload, preview settings or rendering diagnostic",
              "content" => %{"text/html" => %{"schema" => %{"type" => "string"}}}
            })
        },
        "/svg-to-png" => %{
          "post" =>
            upload_operation(
              "Validate and convert uploaded or pasted SVG to PNG; uploaded SVG takes precedence",
              %{
                "svg_file" => %{"type" => "string", "format" => "binary"},
                "svg" => %{
                  "type" => "string",
                  "description" => "SVG XML when no file is uploaded"
                },
                "width" => %{
                  "type" => "integer",
                  "minimum" => 1,
                  "description" =>
                    "Optional pixel width; fits within both dimensions when both are supplied"
                },
                "height" => %{
                  "type" => "integer",
                  "minimum" => 1,
                  "description" => "Optional pixel height; aspect ratio is preserved"
                },
                "disposition" => disposition_schema()
              },
              [],
              "image/png"
            )
            |> put_in(["responses", "422"], %{
              "description" => "Form, SVG validation, conversion, or PNG decoding diagnostic",
              "content" => %{"text/html" => %{"schema" => %{"type" => "string"}}}
            })
            |> put_in(
              ["requestBody", "content", "multipart/form-data", "schema", "anyOf"],
              [%{"required" => ["svg_file"]}, %{"required" => ["svg"]}]
            )
        },
        "/html-to-pdf" => %{
          "post" =>
            upload_operation(
              "Render uploaded or pasted HTML as PDF. An uploaded file takes precedence.",
              %{
                "html_file" => %{"type" => "string", "format" => "binary"},
                "html" => %{"type" => "string"},
                "pdf_version" => %{"type" => "string", "enum" => ["1", "2"], "default" => "1"},
                "page_size" => %{"type" => "string"},
                "orientation" => %{"type" => "string", "enum" => ["portrait", "landscape"]},
                "margin" => %{"type" => "string"},
                "unsupported_glyphs" => %{"type" => "string", "enum" => ["replace", "error"]},
                "forms" => %{
                  "type" => "string",
                  "enum" => ["interactive", "static"],
                  "default" => "interactive"
                },
                "outlines_mode" => %{
                  "type" => "string",
                  "enum" => ["none", "headings", "exact"]
                },
                "outlines" => %{"type" => "string", "description" => "Exact outline JSON"},
                "disposition" => disposition_schema()
              },
              ["page_size", "orientation"],
              "application/pdf"
            )
            |> put_in(["requestBody", "content", "multipart/form-data", "schema", "anyOf"], [
              %{"required" => ["html_file"]},
              %{"required" => ["html"], "properties" => %{"html" => %{"pattern" => "\\S"}}}
            ])
            |> put_in(["responses", "422"], %{
              "description" =>
                "Missing HTML source, invalid form options, or rendering diagnostic",
              "content" => %{"text/html" => %{"schema" => %{"type" => "string"}}}
            })
        },
        "/outlines" => %{
          "post" =>
            upload_operation(
              "Inspect an uploaded PDF's outlines",
              pdf_properties(),
              ["pdf"],
              "text/html"
            )
        },
        "/outlines/detect" => %{
          "post" =>
            upload_operation(
              "Preview existing or best-effort detected PDF outlines",
              pdf_properties(),
              ["pdf"],
              "text/html"
            )
        },
        "/outlines/automatic" => %{
          "post" =>
            upload_operation(
              "Detect and write PDF outlines",
              pdf_properties(%{"disposition" => disposition_schema()}),
              ["pdf"],
              "application/pdf"
            )
        },
        "/outlines/update" => %{
          "post" =>
            upload_operation(
              "Replace PDF outlines from exact JSON",
              pdf_properties(%{
                "outlines" => %{"type" => "string", "description" => "Exact outline JSON"},
                "disposition" => disposition_schema()
              }),
              ["pdf", "outlines"],
              "application/pdf"
            )
        },
        "/compare" => %{
          "post" =>
            upload_operation(
              "Compare two PDFs and return a formatted JSON report or a review PDF",
              %{
                "original" => %{"type" => "string", "format" => "binary"},
                "revised" => %{"type" => "string", "format" => "binary"},
                "original_password" => %{"type" => "string", "format" => "password"},
                "revised_password" => %{"type" => "string", "format" => "password"},
                "mode" => %{
                  "type" => "string",
                  "enum" => ["strict", "content", "visual"],
                  "default" => "strict"
                },
                "output" => %{
                  "type" => "string",
                  "enum" => ["report", "side_by_side", "tracked_changes", "overlay"],
                  "default" => "report"
                },
                "pages" => %{"type" => "string", "enum" => ["all", "changed"], "default" => "all"},
                "summary" => %{
                  "type" => "string",
                  "enum" => ["true", "false"],
                  "default" => "true"
                },
                "disposition" => disposition_schema()
              },
              ["original", "revised"],
              "text/html"
            )
            |> put_in(["responses", "200", "content", "application/pdf"], %{
              "schema" => %{"type" => "string", "format" => "binary"}
            })
            |> put_in(["responses", "422"], %{
              "description" => "Invalid upload, comparison options or input document",
              "content" => %{"text/html" => %{"schema" => %{"type" => "string"}}}
            })
        },
        "/text" => %{
          "post" =>
            upload_operation(
              "Extract plain text or positioned spans from a PDF",
              %{
                "pdf" => %{"type" => "string", "format" => "binary"},
                "mode" => %{
                  "type" => "string",
                  "enum" => ["text_layout", "text_source", "spans_source", "spans_visual"]
                }
              },
              ["pdf", "mode"],
              "text/html"
            )
        },
        "/info" => %{
          "post" =>
            upload_operation(
              "Inspect PDF metadata, encryption, page count, and page sizes",
              %{"pdf" => %{"type" => "string", "format" => "binary"}},
              ["pdf"],
              "text/html"
            )
            |> Map.put("description", "Send Accept: application/json for editable metadata only.")
            |> put_in(["responses", "200", "content", "application/json"], %{
              "schema" => %{
                "type" => "object",
                "properties" => Map.new(@metadata_fields, &{&1, %{"type" => ["string", "null"]}})
              }
            })
            |> put_in(["responses", "422"], %{
              "description" => "Invalid upload or unreadable PDF information",
              "content" => %{"text/html" => %{"schema" => %{"type" => "string"}}}
            })
        },
        "/info/update" => %{
          "post" =>
            upload_operation(
              "Apply a metadata patch and return the updated PDF",
              info_update_properties(),
              ["pdf"],
              "application/pdf"
            )
        },
        "/tokenize" => %{
          "post" =>
            upload_operation(
              "Tokenize an uploaded PDF or pasted PDF syntax",
              %{
                "pdf" => %{"type" => "string", "format" => "binary"},
                "source" => %{"type" => "string"}
              },
              [],
              "text/html"
            )
            |> put_in(["requestBody", "content", "multipart/form-data", "schema", "anyOf"], [
              %{"required" => ["pdf"]},
              %{"required" => ["source"], "properties" => %{"source" => %{"pattern" => "\\S"}}}
            ])
            |> put_in(["responses", "422"], %{
              "description" => "Missing tokenizer input or a tokenization diagnostic",
              "content" => %{"text/html" => %{"schema" => %{"type" => "string"}}}
            })
        }
      }
    }
  end

  defp response_operation(summary, content_type) do
    %{
      "summary" => summary,
      "responses" => %{
        "200" => %{
          "description" => "Successful response",
          "content" => %{content_type => %{"schema" => %{"type" => "string"}}}
        }
      }
    }
  end

  defp upload_operation(summary, properties, required, response_type) do
    response_operation(summary, response_type)
    |> Map.put("requestBody", %{
      "required" => true,
      "content" => %{
        "multipart/form-data" => %{
          "schema" => %{
            "type" => "object",
            "properties" => properties,
            "required" => required
          }
        }
      }
    })
  end

  defp disposition_schema do
    %{"type" => "string", "enum" => ["inline", "attachment"], "default" => "inline"}
  end

  defp pdf_properties(additional \\ %{}) do
    Map.put(additional, "pdf", %{"type" => "string", "format" => "binary"})
  end

  defp stamp_text_properties(additional) do
    pdf_properties(
      Map.merge(
        %{
          "pages" => %{"type" => "string", "examples" => ["1,3-5"]},
          "position" => %{"type" => "string"},
          "size" => %{"type" => "number", "exclusiveMinimum" => 0},
          "margin" => %{"type" => "number", "minimum" => 0},
          "color" => %{"type" => "string", "pattern" => "^#[0-9A-Fa-f]{6}$"},
          "opacity" => %{"type" => "number", "minimum" => 0, "maximum" => 1},
          "rotation" => %{"type" => "number"},
          "disposition" => disposition_schema()
        },
        additional
      )
    )
  end

  defp info_update_properties do
    text_fields =
      for field <- @metadata_fields,
          into: %{} do
        {field, %{"type" => "string"}}
      end

    removal_fields =
      for field <- @metadata_fields,
          into: %{} do
        {"remove_#{field}", %{"type" => "string", "enum" => ["on"]}}
      end

    text_fields
    |> Map.merge(removal_fields)
    |> Map.put("pdf", %{"type" => "string", "format" => "binary"})
    |> Map.put("disposition", disposition_schema())
  end
end
