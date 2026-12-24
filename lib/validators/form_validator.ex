defmodule NativeElixirPdfUtilities.Validators.FormValidator do
  @moduledoc false
  import Bitwise
  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.HtmlToPdf.Font
  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Validators.IncrementalValidator
  alias NativeElixirPdfUtilities.Validators.PdfVersionValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.FormInspectionValidator
  alias NativeElixirPdfUtilities.Validators.CollectionValidator

  @inherited ~w(FT Ff V DV DA Q Opt MaxLen)
  @typep walk_state :: %{
           fields: [map()],
           nodes: map(),
           named_roots: map(),
           seen: map(),
           widgets: map(),
           version: PdfVersionValidator.version() | nil
         }

  @doc false
  @spec initial_choice_field(map()) :: %{
          flags: non_neg_integer(),
          value: binary() | [binary()] | nil,
          indices: [non_neg_integer()],
          listbox: boolean()
        }
  def initial_choice_field(selection) do
    # PDF Combo and MultiSelect bits are fixed format invariants.
    %{
      flags:
        if(selection.listbox, do: 0, else: 131_072) +
          if(selection.multiple, do: 2_097_152, else: 0),
      value:
        cond do
          selection.multiple -> selection.values
          selection.selected_ids == [] -> nil
          true -> selection.value
        end,
      indices: selection.selected_indices,
      listbox: selection.listbox
    }
  end

  @doc false
  @spec password_display_text(String.t(), :style | :forms) ::
          {:ok, String.t()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def password_display_text(value, stage \\ :forms) do
    count = String.length(value)
    # Bound the rendered bytes before allocating the grapheme masks. Form writes
    # also reserve aggregate appearance bytes before reaching this helper.
    if count * byte_size("•") <= Limits.get(:max_output_bytes) do
      {:ok, String.duplicate("•", count)}
    else
      Diagnostics.error(
        stage,
        :resource_limit_exceeded,
        "password display exceeds max_output_bytes; reduce the value",
        module: __MODULE__
      )
    end
  end

  @doc false
  @spec inspect_document(PdfValidator.context()) :: {:ok, map()} | {:error, {atom(), map()}}
  def inspect_document(context) do
    FormInspectionValidator.with_scope(context.document, fn ->
      with {:ok, form_value} <-
             PdfValidator.optional_entry(context.document, context.catalog, "AcroForm", %{}),
           {:ok, form} <- PdfValidator.dictionary(context.document, form_value),
           false <- Map.has_key?(form, "XFA"),
           {:ok, roots} <- PdfValidator.resolve(context.document, Map.get(form, "Fields", [])),
           true <- is_list(roots),
           {:ok, widgets} <- page_widgets(context),
           {:ok, state} <-
             walk(context.document, roots, Map.take(form, @inherited), "", 0, %{
               fields: [],
               nodes: %{},
               named_roots: %{},
               seen: %{},
               widgets: widgets,
               version: context.declaration.version
             }),
           fields <- Enum.reverse(state.fields),
           true <- length(Enum.uniq_by(fields, & &1.name)) == length(fields) do
        {:ok,
         %{
           form: form,
           roots: roots,
           fields: fields,
           nodes: state.nodes,
           named_roots: state.named_roots,
           field_names: state.seen
         }}
      else
        true ->
          error(:unsupported_form, "XFA forms are unsupported; supply an AcroForm PDF")

        false ->
          error(
            :invalid_form,
            "AcroForm Fields must be an array with unique fully qualified names"
          )

        {:error, _} = failure ->
          failure
      end
    end)
  end

  @doc false
  @spec options(term(), :fill | :flatten) ::
          {:ok, map(), IncrementalValidator.request()} | {:error, {atom(), map()}}
  def options(opts, operation) do
    allowed =
      if operation == :fill,
        do: [:flatten, :appearance, :pdf_version, :password],
        else: [:fields, :pdf_version, :password]

    with :ok <- validate_options(opts, operation, allowed),
         {:ok, target} <- IncrementalValidator.target(Keyword.take(opts, [:pdf_version])) do
      {:ok, Map.new(opts), target}
    end
  end

  defp validate_options(opts, operation, allowed) do
    cond do
      not Keyword.keyword?(opts) ->
        error(:invalid_options, "form options must be a keyword list")

      Enum.any?(Keyword.keys(opts), &(&1 not in allowed)) or
          length(Keyword.keys(opts)) != length(Enum.uniq(Keyword.keys(opts))) ->
        error(:invalid_options, "unknown or repeated form option")

      operation == :fill and not is_boolean(Keyword.get(opts, :flatten, false)) ->
        error(:invalid_options, "flatten must be a boolean")

      operation == :fill and Keyword.get(opts, :appearance, :fit) not in [:fit, :source] ->
        error(:invalid_options, "appearance must be :fit or :source")

      operation == :flatten and Keyword.get(opts, :fields, :all) != :all ->
        with {:ok, count} <-
               CollectionValidator.bounded_length(opts[:fields], Limits.get(:max_entries)),
             true <- Enum.all?(opts[:fields], &is_binary/1),
             true <- length(Enum.uniq(opts[:fields])) == count do
          :ok
        else
          :limit_exceeded ->
            error(:resource_limit_exceeded, "field selection exceeds max_entries")

          _ ->
            error(:invalid_options, "fields must be :all or a list of unique field names")
        end

      true ->
        :ok
    end
  end

  @doc false
  @spec prepare_values(term()) :: {:ok, map()} | {:error, {atom(), map()}}
  def prepare_values(values) do
    if is_map(values) and not is_struct(values) and Enum.all?(Map.keys(values), &is_binary/1),
      do: {:ok, values},
      else:
        error(
          :invalid_form_value,
          "field values must be a map keyed by fully qualified string names"
        )
  end

  @doc false
  @spec prepare_write(map(), map(), map(), map(), :fill | :flatten) ::
          {:ok, [map()]} | {:error, {atom(), map()}}
  def prepare_write(context, form, values, opts, operation) do
    FormInspectionValidator.with_scope(context.document, fn ->
      selected =
        case operation do
          :fill ->
            Map.keys(values)

          :flatten ->
            case Map.get(opts, :fields, :all) do
              :all -> Enum.map(form.fields, & &1.name)
              fields -> fields
            end
        end

      selected = MapSet.new(selected)
      names = MapSet.new(Enum.map(form.fields, & &1.name))

      legacy_svg? =
        Enum.any?(context.document.objects, fn {_ref, object} ->
          is_map(object.value) and
            Enum.any?(
              ~w(NEPUEffectProgram NEPUEffectRegion NEPUSvgEditLeaf),
              &Map.has_key?(object.value, &1)
            )
        end) or
          Enum.any?(form.fields, fn field ->
            Enum.any?(field.widgets, &Map.has_key?(&1.dictionary, "NEPUEffectKey"))
          end)

      with :ok <- NativeElixirPdfUtilities.Validators.ModificationValidator.validate(context) do
        cond do
          Enum.any?(selected, &(not MapSet.member?(names, &1))) ->
            error(
              :unknown_form_field,
              "unknown field name; inspect Forms.fields/1 for available names"
            )

          true ->
            additional = if operation == :fill and Map.get(opts, :flatten, false), do: 2, else: 1

            with :ok <-
                   if(MapSet.size(selected) == 0,
                     do: :ok,
                     else: IncrementalValidator.validate_revision_capacity(context, additional)
                   ) do
              Enum.filter(form.fields, &MapSet.member?(selected, &1.name))
              |> Enum.reduce_while({:ok, [], 0, 0}, fn field, {:ok, acc, count, bytes} ->
                value = Map.get(values, field.name, field.value)

                with :ok <- writable(field, operation, legacy_svg?),
                     {:ok, value} <-
                       if(operation == :flatten,
                         do: {:ok, value},
                         else: field_value(field, value)
                       ),
                     {:ok, count, bytes} <-
                       reserve_appearances(field, value, operation, count, bytes),
                     {:ok, appearances} <-
                       prepare_appearances(
                         field,
                         value,
                         operation,
                         Map.get(opts, :appearance, :fit)
                       ),
                     :ok <- button_appearances(context.document, field) do
                  {:cont,
                   {:ok,
                    [
                      Map.merge(field, %{
                        new_value: value,
                        widgets:
                          if(operation == :fill,
                            do: prepare_fill_widgets(field, value),
                            else: field.widgets
                          ),
                        appearances: appearances
                      })
                      | acc
                    ], count, bytes}}
                else
                  {:error, {reason, diagnostic}} ->
                    {:halt, {:error, {reason, Map.put(diagnostic, :source, field.name)}}}
                end
              end)
              |> case do
                {:ok, fields, _count, _bytes} -> {:ok, Enum.reverse(fields)}
                failure -> failure
              end
            end
        end
      end
    end)
  end

  @doc false
  @spec prepare_filled_form(map(), [map()]) :: map()
  def prepare_filled_form(form, fields) do
    updated = MapSet.new(fields, & &1.ref)

    # Untouched appearances can be missing or stale. Only a complete fill
    # proves that every field now has an appearance consistent with its value.
    if Enum.all?(form.fields, &MapSet.member?(updated, &1.ref)) do
      Map.put(form.form, "NeedAppearances", false)
    else
      form.form
    end
  end

  @doc false
  @spec capacity(map(), non_neg_integer()) :: :ok | {:error, {atom(), map()}}
  def capacity(context, count) do
    if context.document.trailer["Size"] + count <= Limits.get(:max_entries),
      do: :ok,
      else:
        error(:resource_limit_exceeded, "PDF object count cannot accommodate form appearances")
  end

  @doc false
  @spec prepare_flatten(map(), [map()], map() | nil) :: {:ok, [map()]} | {:error, {atom(), map()}}
  def prepare_flatten(context, fields, _form \\ nil) do
    Enum.flat_map(fields, & &1.widgets)
    |> Enum.reduce_while({:ok, []}, fn widget, {:ok, acc} ->
      page = Enum.at(context.pages, widget.page - 1)

      with {:ok, resources} <- PdfValidator.dictionary(context.document, page.resources || %{}),
           {:ok, xobjects} <-
             PdfValidator.dictionary(context.document, Map.get(resources, "XObject", %{})),
           {:ok, contents} <- PdfValidator.content_references(context.document, page.dictionary),
           {:ok, annots} <-
             PdfValidator.optional_entry(context.document, page.dictionary, "Annots", []),
           {:ok, placement} <-
             flatten_placement(context.document, widget, %{
               widget: widget,
               page: page,
               resources: Map.put(resources, "XObject", xobjects),
               contents: contents,
               annots: annots
             }) do
        {:cont, {:ok, [placement | acc]}}
      else
        {:error, _} = failure -> {:halt, failure}
      end
    end)
    |> case do
      {:ok, placements} ->
        placements
        |> Enum.group_by(& &1.widget.page)
        |> Enum.sort_by(&elem(&1, 0))
        |> Enum.reduce_while({:ok, []}, fn {page, placements}, {:ok, pages} ->
          case order_flattened_widgets(context.document, placements) do
            {:ok, ordered} ->
              {:cont, {:ok, [ordered | pages]}}

            {:error, {reason, diagnostic}} ->
              {:halt,
               {:error, {reason, Diagnostics.with_context(diagnostic, source: "page #{page}")}}}
          end
        end)
        |> case do
          {:ok, pages} -> {:ok, pages |> Enum.reverse() |> List.flatten()}
          error -> error
        end

      failure ->
        failure
    end
  end

  # Page content paints below the entire live annotation array. Only a retained
  # annotation preceding a selected, visible widget can reverse their order.
  defp order_flattened_widgets(document, placements) do
    selected = Map.new(placements, &{&1.widget.ref, &1})

    hd(placements).annots
    |> Enum.reverse()
    |> Enum.reduce_while({[], [], 0}, fn ref, {ordered, painted, count} = state ->
      case Map.fetch(selected, ref) do
        {:ok, %{stream: nil} = placement} ->
          {:cont, {[placement | ordered], painted, count}}

        {:ok, placement} ->
          {:cont, {[placement | ordered], [placement.painted_rect | painted], count + 1}}

        :error when count == 0 ->
          {:cont, state}

        :error ->
          case validate_retained_annotation(document, hd(placements).page, ref, painted, count) do
            :ok -> {:cont, state}
            error -> {:halt, error}
          end
      end
    end)
    |> case do
      {ordered, _, _} ->
        if Enum.any?(ordered, &Map.get(&1, :layer)) do
          # Page resources can be inherited, with a shared indirect Properties
          # dictionary. Add layer names to a page-local copy in the writer.
          with {:ok, entry} <-
                 PdfValidator.optional_entry(document, hd(ordered).resources, "Properties", %{}),
               {:ok, properties} <- PdfValidator.dictionary(document, entry) do
            {:ok, Enum.map(ordered, &put_in(&1.resources["Properties"], properties))}
          end
        else
          {:ok, ordered}
        end

      error ->
        error
    end
  end

  defp validate_retained_annotation(document, page, ref, painted, count) do
    with {:ok, annotation} <- PdfValidator.dictionary(document, ref),
         {:ok, flags} <- PdfValidator.optional_entry(document, annotation, "F", 0) do
      cond do
        not is_integer(flags) or flags < 0 ->
          error(:invalid_form, "retained annotation F flags must be a non-negative integer")

        hidden_flags(flags) ->
          :ok

        true ->
          with {:ok, [x0, y0, x1, y1]} <-
                 PdfValidator.number_array(document, annotation["Rect"], 4),
               {:ok, _, [left, bottom, right, top]} <-
                 annotation_frame(document, page, flags, [
                   min(x0, x1),
                   min(y0, y1),
                   max(x0, x1),
                   max(y0, y1)
                 ]),
               :ok <-
                 NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.reserve(
                   :max_work,
                   count,
                   :forms
                 ) do
            overlaps? =
              Enum.any?(painted, fn [widget_left, widget_bottom, widget_right, widget_top] ->
                max(left, widget_left) < min(right, widget_right) and
                  max(bottom, widget_bottom) < min(top, widget_top)
              end)

            if overlaps? and not borderless_link?(document, annotation) do
              error(
                :unsupported_form,
                "flattening would move a widget behind an overlapping retained annotation"
              )
            else
              :ok
            end
          end
      end
    end
  end

  # A link with no normal appearance and zero border width has no resting paint.
  # A BS dictionary takes precedence over the legacy Border array.
  @doc false
  @spec borderless_link?(PdfValidator.document(), map()) :: boolean()
  def borderless_link?(document, annotation) do
    with true <- PdfValidator.named?(document, annotation["Subtype"], "Link"),
         {:ok, appearance} <- PdfValidator.optional_entry(document, annotation, "AP", %{}),
         true <- is_map(appearance),
         {:ok, nil} <- PdfValidator.optional_entry(document, appearance, "N", nil),
         {:ok, style} <- PdfValidator.optional_entry(document, annotation, "BS", nil) do
      width =
        case style do
          nil ->
            with {:ok, [_, _, width | _]} <- PdfValidator.resolve(document, annotation["Border"]),
                 do: PdfValidator.resolve(document, width)

          style when is_map(style) ->
            PdfValidator.optional_entry(document, style, "W", 1)

          _ ->
            :invalid
        end

      width == {:ok, 0}
    else
      _ -> false
    end
  end

  @doc "Prepares a canonically validated ordered static native appearance using the shared AP placement rule."
  @spec prepare_static_placement(map(), map()) :: {:ok, map()} | {:error, {atom(), map()}}
  def prepare_static_placement(context, static) do
    with {:ok, resources} <-
           PdfValidator.dictionary(context.document, static.page.resources || %{}),
         {:ok, xobjects} <-
           PdfValidator.dictionary(context.document, Map.get(resources, "XObject", %{})),
         {:ok, contents} <-
           PdfValidator.content_references(context.document, static.page.dictionary) do
      widget = %{
        ref: static.ref,
        dictionary: static.dictionary,
        page: static.page_index,
        rect: static.rect,
        ap: static.ap,
        normal: static.normal,
        states: [],
        flags: static.flags,
        hidden: hidden_flags(static.flags)
      }

      flatten_placement(context.document, widget, %{
        widget: widget,
        page: static.page,
        resources: Map.put(resources, "XObject", xobjects),
        contents: contents,
        annots: static.annots
      })
    end
  end

  # Hidden and NoView suppress screen artwork. Print does not affect this policy.
  @doc false
  @spec normal_appearance(map()) :: term()
  def normal_appearance(widget) do
    if widget.states == [],
      do: widget.ap["N"],
      else: widget.normal[widget.appearance_state]
  end

  @doc false
  @spec flatten_placement(PdfValidator.document(), map(), map()) ::
          {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def flatten_placement(document, widget, placement) do
    if widget.hidden do
      {:ok, Map.put(placement, :stream, nil)}
    else
      normal = normal_appearance(widget)

      with {:ok, layer} <- flatten_layer(document, widget.dictionary),
           {:ok, frame, painted_rect} <-
             annotation_frame(document, placement.page, widget.flags, widget.rect),
           {:ok, stream} <- PdfValidator.validate_stream(document, normal),
           {:ok, bbox} <- PdfValidator.number_array(document, stream.dictionary["BBox"], 4),
           {:ok, matrix} <-
             PdfValidator.number_array(
               document,
               Map.get(stream.dictionary, "Matrix", [1, 0, 0, 1, 0, 0]),
               6
             ) do
        [a, b, c, d, e, f] = matrix
        [x0, y0, x1, y1] = bbox
        corners = for x <- [x0, x1], y <- [y0, y1], do: {a * x + c * y + e, b * x + d * y + f}
        xs = Enum.map(corners, &elem(&1, 0))
        ys = Enum.map(corners, &elem(&1, 1))
        min_x = Enum.min(xs)
        min_y = Enum.min(ys)
        width = Enum.max(xs) - min_x
        height = Enum.max(ys) - min_y
        [left, bottom, right, top] = widget.rect

        if width > 0 and height > 0 and x0 != x1 and y0 != y1 and
             invertible_appearance_matrix?(a, b, c, d) do
          sx = (right - left) / width
          sy = (top - bottom) / height
          placement_matrix = [sx, 0, 0, sy, left - sx * min_x, bottom - sy * min_y]

          placement_matrix =
            if frame,
              do: PdfValidator.multiply_matrices(frame, placement_matrix),
              else: placement_matrix

          composed = PdfValidator.multiply_matrices(placement_matrix, matrix)
          [combined_a, combined_b, combined_c, combined_d, _, _] = composed

          if sx > 0 and sy > 0 and (combined_a != 0 or combined_b != 0) and
               (combined_c != 0 or combined_d != 0) do
            case PdfValidator.validate_geometry_numbers(placement_matrix ++ composed) do
              :ok ->
                {:ok,
                 Map.merge(placement, %{
                   stream: stream.ref,
                   layer: layer,
                   painted_rect: painted_rect,
                   matrix: placement_matrix
                 })}

              failure ->
                appearance_geometry_error(widget, failure)
            end
          else
            appearance_geometry_error(widget)
          end
        else
          Diagnostics.error(
            :forms,
            :unsupported_form,
            "appearance has a degenerate BBox or Matrix",
            source: "widget #{inspect(widget.ref)} on page #{widget.page}"
          )
        end
      end
    end
  rescue
    ArithmeticError -> appearance_geometry_error(widget)
  end

  # Compare a*d and b*c exactly for the admitted PDF numbers. A floating-point
  # product can round a narrow, invertible shear to the same value on both sides.
  defp invertible_appearance_matrix?(a, b, c, d) do
    [{an, ad}, {bn, bd}, {cn, cd}, {dn, dd}] =
      Enum.map([a, b, c, d], fn number ->
        if is_integer(number), do: {number, 1}, else: Float.ratio(number)
      end)

    an * dn * bd * cd != bn * cn * ad * dd
  end

  # NoRotate keeps the upper-left corner fixed in default user space (PDF 12.5.3).
  # Apply the same transform to artwork and to the bounds used for stacking.
  defp annotation_frame(document, page, flags, rect) do
    if (flags &&& 16) == 0 do
      {:ok, nil, rect}
    else
      case PdfValidator.resolve(document, page.rotate || 0) do
        {:ok, degrees} when is_integer(degrees) and rem(degrees, 90) == 0 ->
          rotated_frame(Integer.mod(degrees, 360), rect)

        {:ok, _} ->
          error(:invalid_form, "NoRotate requires a page rotation in multiples of 90 degrees")

        failure ->
          failure
      end
    end
  end

  @doc false
  @spec rotated_frame(integer(), [number()]) :: {:ok, [number()] | nil, [number()]}
  def rotated_frame(rotation, [l, b, r, t] = rect) do
    case rotation do
      0 -> {:ok, nil, rect}
      90 -> {:ok, [0, 1, -1, 0, l + t, t - l], [l, t, l + (t - b), t + (r - l)]}
      180 -> {:ok, [-1, 0, 0, -1, 2 * l, 2 * t], [l - (r - l), t, l, t + (t - b)]}
      270 -> {:ok, [0, -1, 1, 0, l - t, t + l], [l - (t - b), t - (r - l), l, t]}
    end
  end

  defp flatten_layer(document, dictionary) do
    membership = dictionary["OC"]

    with {:ok, group} <- PdfValidator.resolve(document, membership) do
      case group do
        nil ->
          {:ok, nil}

        %{"Type" => type} ->
          with {:ok, type} <- PdfValidator.resolve(document, type) do
            if type == {:name, "OCMD"} or
                 (type == {:name, "OCG"} and match?({:ref, _}, membership)),
               do: {:ok, membership},
               else:
                 error(
                   :unsupported_form,
                   "widget OC requires an indirect group or a membership dictionary"
                 )
          end

        _ ->
          error(:unsupported_form, "widget OC requires an optional-content dictionary")
      end
    end
  end

  defp appearance_geometry_error(widget, failure \\ nil) do
    {reason, detail} =
      case failure do
        {:error, {:resource_limit_exceeded, diagnostic}} ->
          {:resource_limit_exceeded, diagnostic.message}

        _ ->
          {:invalid_form, "values must remain representable within max_numeric_magnitude"}
      end

    source = "widget #{inspect(widget.ref)} on page #{widget.page}"

    Diagnostics.error(:forms, reason, "appearance geometry for #{source}: #{detail}",
      source: source,
      module: __MODULE__
    )
  end

  defp page_widgets(context) do
    context.pages
    |> Enum.with_index(1)
    |> Enum.reduce_while({:ok, %{}}, fn {page, number}, {:ok, acc} ->
      with {:ok, annots} <-
             PdfValidator.optional_entry(context.document, page.dictionary, "Annots", []),
           true <- is_list(annots) do
        with :ok <-
               FormInspectionValidator.reserve(
                 :max_entries,
                 length(annots),
                 "Annots"
               ) do
          {:cont,
           {:ok,
            annots
            |> Enum.with_index()
            |> Enum.reduce(acc, fn {value, index}, acc ->
              Map.update(acc, value, [{number, index}], &[{number, index} | &1])
            end)}}
        else
          error -> {:halt, error}
        end
      else
        false -> {:halt, error(:invalid_form, "page Annots must be an array")}
        {:error, _} = failure -> {:halt, failure}
      end
    end)
  end

  @spec walk(map(), list(), map(), String.t(), non_neg_integer(), walk_state()) ::
          {:ok, walk_state()} | {:error, {atom(), map()}}
  defp walk(document, refs, inherited, prefix, depth, state) do
    cond do
      depth > Limits.get(:max_depth) ->
        error(:resource_limit_exceeded, "field tree exceeds max_depth")

      true ->
        Enum.reduce_while(refs, {:ok, state}, fn ref, {:ok, state} ->
          cond do
            map_size(state.seen) >= Limits.get(:max_entries) ->
              {:halt, error(:resource_limit_exceeded, "field tree exceeds max_entries")}

            not match?({:ref, _}, ref) or Map.has_key?(state.seen, ref) ->
              {:halt,
               error(
                 :invalid_form,
                 "field tree requires unique indirect references without cycles"
               )}

            true ->
              with {:ok, dictionary} <- PdfValidator.dictionary(document, ref),
                   {:ok, partial_value} <-
                     PdfValidator.optional_entry(document, dictionary, "T", {:string, ""}),
                   {:ok, partial} <- text(partial_value, state.version),
                   {:ok, kids} <- PdfValidator.resolve(document, Map.get(dictionary, "Kids", [])),
                   true <-
                     is_list(kids) and
                       length(kids) + 1 + map_size(state.seen) <=
                         Limits.get(:max_entries),
                   {:ok, child_dicts, terminals} <- resolve_children(document, kids),
                   {:ok, subtype} <- PdfValidator.resolve(document, dictionary["Subtype"]),
                   {:ok, name} <- prepare_field_name(prefix, partial) do
                effective = Map.merge(inherited, Map.take(dictionary, @inherited))

                state = %{
                  state
                  | seen: Map.put(state.seen, ref, name),
                    nodes: Map.put(state.nodes, ref, Map.put(dictionary, "Kids", kids)),
                    named_roots:
                      if(prefix == "" and partial != "",
                        do: Map.put(state.named_roots, ref, partial),
                        else: state.named_roots
                      )
                }

                result =
                  if kids != [] and not terminals do
                    walk(document, kids, effective, name, depth + 1, state)
                  else
                    widgets =
                      if subtype == {:name, "Widget"},
                        do: [{ref, dictionary}],
                        else: child_dicts

                    with true <-
                           length(Enum.uniq(kids)) == length(kids) and
                             Enum.all?(kids, &(not Map.has_key?(state.seen, &1))),
                         {:ok, field} <-
                           prepare_field(
                             document,
                             ref,
                             dictionary,
                             effective,
                             name,
                             widgets,
                             state.widgets,
                             state.version
                           ) do
                      {:ok,
                       %{
                         state
                         | fields: [field | state.fields],
                           seen: Enum.reduce(kids, state.seen, &Map.put(&2, &1, nil)),
                           nodes:
                             Enum.reduce(child_dicts, state.nodes, fn {ref, dict}, acc ->
                               Map.put(acc, ref, dict)
                             end)
                       }}
                    else
                      false ->
                        error(:invalid_form, "widgets must have unique references without cycles")

                      {:error, _} = failure ->
                        failure
                    end
                  end

                case result do
                  {:ok, state} -> {:cont, {:ok, state}}
                  failure -> {:halt, failure}
                end
              else
                false -> {:halt, error(:invalid_form, "field Kids must be an array")}
                {:error, _} = failure -> {:halt, failure}
              end
          end
        end)
    end
  end

  defp prepare_field_name(prefix, partial) do
    bytes =
      byte_size(prefix) + byte_size(partial) + if(prefix != "" and partial != "", do: 1, else: 0)

    if bytes > Limits.get(:max_input_bytes) do
      error(:resource_limit_exceeded, "field name exceeds max_input_bytes")
    else
      with :ok <- FormInspectionValidator.reserve(:max_decoded_bytes, bytes, partial) do
        {:ok, Enum.reject([prefix, partial], &(&1 == "")) |> Enum.join(".")}
      end
    end
  end

  defp resolve_children(document, refs) do
    Enum.reduce_while(refs, {:ok, [], true}, fn ref, {:ok, children, terminals} ->
      with {:ok, dictionary} <- PdfValidator.dictionary(document, ref),
           {:ok, subtype} <- PdfValidator.resolve(document, dictionary["Subtype"]) do
        terminal = subtype == {:name, "Widget"} and not Map.has_key?(dictionary, "T")
        {:cont, {:ok, [{ref, dictionary} | children], terminals and terminal}}
      else
        failure -> {:halt, failure}
      end
    end)
    |> case do
      {:ok, children, terminals} -> {:ok, Enum.reverse(children), terminals}
      failure -> failure
    end
  end

  defp prepare_field(
         document,
         ref,
         dictionary,
         effective,
         name,
         widget_dicts,
         page_widgets,
         version
       ) do
    resolved_metadata =
      effective
      |> Map.take(~w(FT Ff Q MaxLen))
      |> Enum.reduce_while({:ok, effective}, fn {key, value}, {:ok, metadata} ->
        case PdfValidator.resolve(document, value) do
          {:ok, resolved} -> {:cont, {:ok, Map.put(metadata, key, resolved)}}
          {:error, _} = failure -> {:halt, failure}
        end
      end)

    with {:ok, effective} <- resolved_metadata,
         flags = Map.get(effective, "Ff", 0),
         true <- name != "" and is_integer(flags) and flags >= 0,
         :ok <- field_metadata(effective),
         {:ok, choices} <- choices(document, Map.get(effective, "Opt", []), version),
         {:ok, widgets} <-
           widgets(document, widget_dicts, page_widgets, effective["FT"] == {:name, "Sig"}),
         type <-
           (case effective["FT"] do
              {:name, "Tx"} ->
                :text

              {:name, "Btn"} ->
                cond do
                  (flags &&& 65_536) != 0 -> :pushbutton
                  (flags &&& 32_768) != 0 -> :radio
                  true -> :checkbox
                end

              {:name, "Ch"} ->
                :choice

              {:name, "Sig"} ->
                :signature

              _ ->
                :unsupported
            end),
         {:ok, value} <- read_value(document, Map.get(effective, "V"), type, version),
         :ok <-
           FormInspectionValidator.reserve(
             :max_decoded_bytes,
             if(is_binary(value), do: byte_size(value), else: 0),
             name
           ) do
      value = if type == :checkbox, do: value not in [nil, "Off"], else: value

      {:ok,
       %{
         ref: ref,
         dictionary: dictionary,
         effective: effective,
         name: name,
         type: type,
         flags: flags,
         read_only: (flags &&& 1) != 0,
         value: value,
         choices: choices,
         widgets: widgets
       }}
    else
      false ->
        error(:invalid_form, "field requires a non-empty name and non-negative integer flags")

      {:error, _} = failure ->
        failure
    end
  end

  defp field_metadata(effective) do
    cond do
      Map.get(effective, "Q", 0) not in [0, 1, 2] ->
        error(:invalid_form, "field Q alignment must be 0, 1 or 2")

      true ->
        :ok
    end
  end

  defp reserve_state_metadata(normal) do
    case normal do
      %{"Subtype" => {:name, "Form"}} ->
        :ok

      states when is_map(states) ->
        with :ok <-
               FormInspectionValidator.reserve(
                 :max_entries,
                 map_size(states),
                 "AP"
               ),
             :ok <-
               FormInspectionValidator.reserve(
                 :max_decoded_bytes,
                 Enum.reduce(states, 0, fn {name, _}, bytes -> bytes + byte_size(name) end),
                 "AP"
               ),
             do: :ok

      _ ->
        :ok
    end
  end

  defp widgets(document, dictionaries, page_widgets, signature?) do
    Enum.reduce_while(dictionaries, {:ok, []}, fn {ref, dictionary}, {:ok, acc} ->
      flags = Map.get(dictionary, "F", 0)

      with true <- is_integer(flags) and flags >= 0,
           true <- match?({:ref, _}, ref),
           [{page, index}] <- Map.get(page_widgets, ref, []),
           {:ok, rect} <- PdfValidator.number_array(document, dictionary["Rect"], 4),
           [left, bottom, right, top] <- rect,
           true <-
             (right > left and top > bottom) or (signature? and right >= left and top >= bottom),
           {:ok, {:name, appearance_state}} <-
             PdfValidator.optional_entry(document, dictionary, "AS", {:name, "Off"}),
           {:ok, ap} <- PdfValidator.dictionary(document, Map.get(dictionary, "AP", %{})),
           {:ok, normal} <- PdfValidator.resolve(document, Map.get(ap, "N")),
           :ok <- reserve_state_metadata(normal),
           {:ok, mk} <- PdfValidator.dictionary(document, Map.get(dictionary, "MK", %{})),
           {:ok, rotation} <- PdfValidator.optional_entry(document, mk, "R", 0),
           {:ok, source_editor} <-
             NativeElixirPdfUtilities.Validators.FormAppearanceValidator.prepare(
               document,
               Map.get(dictionary, "NEPUSourceEditor")
             ) do
        states =
          case normal do
            normal when is_map(normal) ->
              if normal["Subtype"] == {:name, "Form"}, do: [], else: Map.keys(normal)

            _ ->
              []
          end

        widget = %{
          ref: ref,
          dictionary: dictionary,
          flags: flags,
          hidden: hidden_flags(flags),
          paint_index: index,
          page: page,
          rect: rect,
          ap: ap,
          appearance_state: appearance_state,
          states: states,
          normal: normal,
          mk: mk,
          rotation: rotation,
          source_editor: source_editor
        }

        {:cont, {:ok, [widget | acc]}}
      else
        {:error, _} = failure ->
          {:halt, failure}

        {:ok, _} ->
          {:halt, error(:invalid_form, "widget AS appearance state must be a PDF name")}

        _ ->
          {:halt,
           error(
             :invalid_form,
             "widget must have non-negative integer F flags and be an indirect annotation on one page with a positive Rect"
           )}
      end
    end)
    |> case do
      {:ok, widgets} -> {:ok, Enum.reverse(widgets)}
      failure -> failure
    end
  end

  defp choices(document, value, version) do
    with {:ok, values} <- PdfValidator.resolve(document, value), true <- is_list(values) do
      Enum.reduce_while(values, {:ok, []}, fn value, {:ok, choices} ->
        with :ok <- FormInspectionValidator.reserve(:max_entries, 1, "Opt"),
             {:ok, value} <- PdfValidator.resolve(document, value),
             {export, display} =
               (case value do
                  [export, display] -> {export, display}
                  text -> {text, text}
                end),
             {:ok, export} <- PdfValidator.resolve(document, export),
             {:ok, export} <- text(export, version),
             {:ok, display} <- PdfValidator.resolve(document, display),
             {:ok, display} <- text(display, version),
             :ok <-
               FormInspectionValidator.reserve(
                 :max_decoded_bytes,
                 byte_size(export) + byte_size(display),
                 "Opt"
               ) do
          {:cont, {:ok, [%{value: export, label: display} | choices]}}
        else
          failure -> {:halt, failure}
        end
      end)
      |> case do
        {:ok, choices} -> {:ok, Enum.reverse(choices)}
        failure -> failure
      end
    else
      false -> error(:invalid_form, "choice Opt must be an array")
      {:error, _} = failure -> failure
    end
  end

  defp read_value(document, value, type, version) do
    case {type, value} do
      {:signature, value} when is_nil(value) or is_map(value) ->
        {:ok, value}

      {:signature, {:ref, _} = value} ->
        # Signature inspection preserves the opaque value; modification is unsupported.
        {:ok, value}

      {:text, entry} ->
        with {:ok, resolved} <- PdfValidator.resolve_text_or_stream(document, entry) do
          if is_nil(resolved), do: {:ok, nil}, else: text(resolved, version)
        end

      _ ->
        with {:ok, value} <- PdfValidator.resolve(document, value) do
          case {type, value} do
            {_, nil} ->
              {:ok, nil}

            {type, {:name, value}} when type in [:checkbox, :radio, :pushbutton, :unsupported] ->
              {:ok, value}

            {:choice, values} when is_list(values) ->
              Enum.reduce_while(values, {:ok, []}, fn value, {:ok, acc} ->
                with :ok <-
                       FormInspectionValidator.reserve(:max_entries, 1, "V"),
                     {:ok, value} <- PdfValidator.resolve(document, value),
                     {:ok, value} <- text(value, version),
                     :ok <-
                       FormInspectionValidator.reserve(
                         :max_decoded_bytes,
                         byte_size(value),
                         "V"
                       ) do
                  {:cont, {:ok, [value | acc]}}
                else
                  failure -> {:halt, failure}
                end
              end)
              |> case do
                {:ok, values} -> {:ok, Enum.reverse(values)}
                failure -> failure
              end

            {:unsupported, value} when is_map(value) ->
              {:ok, value}

            {type, value} when type in [:choice, :pushbutton, :unsupported] ->
              text(value, version)

            _ ->
              error(:invalid_form, "field V value does not match its #{type} field type")
          end
        end
    end
  end

  defp text(value, version) do
    case value do
      {kind, bytes} when kind in [:string, :hex] ->
        case InfoCodec.decode_text_for_version(bytes, version) do
          {:ok, text} -> {:ok, text}
          :error -> error(:invalid_form, "form text encoding is invalid")
        end

      _ ->
        error(:invalid_form, "form text must be a PDF string")
    end
  end

  defp writable(field, operation, legacy_svg?) do
    cond do
      field.type not in [:text, :checkbox, :radio, :choice] ->
        error(:unsupported_form, "this field type is unsupported")

      operation == :fill and field.read_only ->
        error(:read_only_form_field, "read-only fields cannot be filled")

      legacy_svg? ->
        error(
          :unsupported_form,
          "this PDF contains legacy custom SVG appearance programs that are no longer executed; recreate its fields using ordinary HTML or a supported SVG converter output"
        )

      field.type == :text and (field.flags &&& 33_554_432) != 0 ->
        error(:unsupported_form, "rich-text fields are unsupported")

      comb?(field) and
          (not is_integer(field.effective["MaxLen"]) or field.effective["MaxLen"] <= 0 or
             (field.flags &&& (4096 ||| 8192 ||| 1_048_576)) != 0) ->
        error(
          :unsupported_form,
          "comb fields require positive MaxLen without multiline, password or file-select flags"
        )

      editable_choice?(field) and (field.flags &&& 131_072) == 0 ->
        error(:unsupported_form, "the Edit flag requires a combo box")

      field.widgets == [] ->
        error(:unsupported_form, "field has no visible widgets")

      Map.has_key?(field.dictionary, "A") or Map.has_key?(field.dictionary, "AA") ->
        error(:unsupported_form, "field primary and additional actions are unsupported")

      Enum.any?(
        field.widgets,
        &(Map.has_key?(&1.dictionary, "A") or Map.has_key?(&1.dictionary, "AA"))
      ) ->
        error(:unsupported_form, "widget actions are unsupported")

      Enum.any?(field.widgets, &(not is_integer(&1.rotation) or rem(&1.rotation, 90) != 0)) ->
        error(:unsupported_form, "widget rotation must be an integer multiple of 90 degrees")

      field.type in [:checkbox, :radio] and
          Enum.any?(field.widgets, &("Off" not in &1.states or length(&1.states) != 2)) ->
        error(:unsupported_form, "button widgets require Off and one named on-state appearance")

      field.type == :checkbox and
          length(Enum.uniq(Enum.map(field.widgets, &Enum.sort(&1.states)))) != 1 ->
        error(:unsupported_form, "checkbox widgets must share the same export state")

      true ->
        :ok
    end
  end

  defp button_appearances(document, field) do
    if field.type in [:checkbox, :radio] do
      Enum.flat_map(field.widgets, &Map.values(&1.normal))
      |> Enum.reduce_while(:ok, fn reference, :ok ->
        case PdfValidator.validate_stream(document, reference) do
          {:ok, _} -> {:cont, :ok}
          failure -> {:halt, failure}
        end
      end)
    else
      :ok
    end
  end

  defp field_value(field, value) do
    case field.type do
      :text ->
        value = if is_nil(value), do: "", else: value
        max_length = field.effective["MaxLen"]

        cond do
          not is_binary(value) or not String.valid?(value) ->
            error(:invalid_form_value, "text value must be valid UTF-8")

          byte_size(value) > Limits.get(:max_input_bytes) ->
            error(:resource_limit_exceeded, "text exceeds max_input_bytes")

          not is_nil(max_length) and (not is_integer(max_length) or max_length < 0) ->
            error(:invalid_form, "MaxLen must be a non-negative integer")

          is_integer(max_length) and String.length(value) > max_length ->
            error(:invalid_form_value, "text exceeds the field MaxLen")

          (field.flags &&& 4096) == 0 and String.contains?(value, ["\r", "\n"]) ->
            error(:invalid_form_value, "single-line text cannot contain line breaks")

          true ->
            {:ok, value}
        end

      :checkbox ->
        if is_boolean(value),
          do: {:ok, value},
          else: error(:invalid_form_value, "checkbox value must be a boolean")

      :radio ->
        states = Enum.flat_map(field.widgets, & &1.states) |> Enum.reject(&(&1 == "Off"))

        if is_binary(value) and value in states,
          do: {:ok, value},
          else: error(:invalid_form_value, "radio value must match a declared export state")

      :choice ->
        values = if is_list(value), do: value, else: [value]
        allowed = MapSet.new(field.choices, & &1.value)

        cond do
          value == nil ->
            {:ok, if((field.flags &&& 2_097_152) != 0, do: [], else: nil)}

          editable_choice?(field) ->
            cond do
              not is_binary(value) or not String.valid?(value) or
                  String.contains?(value, ["\r", "\n"]) ->
                error(
                  :invalid_form_value,
                  "editable combo boxes require a single-line UTF-8 value"
                )

              byte_size(value) > Limits.get(:max_input_bytes) ->
                error(:resource_limit_exceeded, "editable combo value exceeds max_input_bytes")

              true ->
                {:ok, value}
            end

          is_list(value) and (field.flags &&& 2_097_152) == 0 ->
            error(:invalid_form_value, "choice permits only one selection")

          not match?({:ok, _}, CollectionValidator.bounded_length(values, MapSet.size(allowed))) or
            length(values) != length(Enum.uniq(values)) or
              not Enum.all?(values, &MapSet.member?(allowed, &1)) ->
            error(:invalid_form_value, "choice values must match distinct declared export values")

          true ->
            {:ok, value}
        end
    end
  end

  defp prepare_fill_widgets(field, value) do
    case field.type do
      :checkbox ->
        Enum.map(field.widgets, fn widget ->
          state = if value, do: Enum.find(widget.states, &(&1 != "Off")), else: "Off"
          Map.put(widget, :new_state, state)
        end)

      :radio ->
        in_unison? = (field.flags &&& 33_554_432) != 0

        # Preserve an existing matching selection; otherwise choose the first
        # matching widget in field order. RadiosInUnison permits all matches.
        selected =
          Enum.find(field.widgets, fn widget ->
            value in widget.states and widget.appearance_state == value
          end) || Enum.find(field.widgets, &(value in &1.states))

        Enum.map(field.widgets, fn widget ->
          on? = value in widget.states and (in_unison? or widget.ref == selected.ref)
          Map.put(widget, :new_state, if(on?, do: value, else: "Off"))
        end)

      _ ->
        field.widgets
    end
  end

  defp reserve_appearances(field, value, operation, count, bytes) do
    count = count + length(field.widgets)

    text_bytes =
      case {operation, field.type} do
        {:fill, :text} ->
          if (field.flags &&& 8192) != 0,
            do: String.length(value) * byte_size("•"),
            else: byte_size(value)

        {:fill, :choice} ->
          if (field.flags &&& 131_072) == 0 do
            Enum.reduce(field.choices, 0, &(byte_size(&1.label) + 1 + &2))
          else
            byte_size(combo_label(field, value))
          end

        _ ->
          0
      end

    bytes = bytes + text_bytes * length(field.widgets)

    if count <= Limits.get(:max_entries) and
         bytes <= Limits.get(:max_output_bytes),
       do: {:ok, count, bytes},
       else:
         error(
           :resource_limit_exceeded,
           "form appearances exceed the aggregate text or widget count limit (max_output_bytes or max_entries)"
         )
  end

  defp prepare_appearances(field, value, operation, appearance) do
    if operation == :flatten or field.type in [:checkbox, :radio] do
      {:ok, []}
    else
      if field.type == :choice and (field.flags &&& 131_072) == 0 do
        prepare_list_box_appearances(field, value, appearance)
      else
        if appearance == :source and not comb?(field) and not editable_choice?(field) and
             Enum.all?(field.widgets, &(not is_nil(&1.source_editor) and &1.rotation == 0)) do
          Enum.reduce_while(field.widgets, {:ok, []}, fn widget, {:ok, frames} ->
            case NativeElixirPdfUtilities.Validators.FormAppearanceValidator.appearance(
                   field,
                   widget.source_editor,
                   value
                 ) do
              {:ok, frame} -> {:cont, {:ok, [frame | frames]}}
              error -> {:halt, error}
            end
          end)
          |> case do
            {:ok, frames} -> {:ok, Enum.reverse(frames)}
            error -> error
          end
        else
          with {:ok, registry} <- Font.load_registry(system_font_discovery: false),
               {:ok, _, font} <- Font.resolve("DejaVu Sans", 400, :normal, registry) do
            field.widgets
            |> Enum.reduce_while({:ok, []}, fn widget, {:ok, pages} ->
              {width, height} = appearance_size(widget)
              cells = if comb?(field), do: field.effective["MaxLen"]

              text =
                case field.type do
                  :text ->
                    if (field.flags &&& 8192) != 0,
                      do: password_display_text(value),
                      else: {:ok, value}

                  :choice ->
                    {:ok, combo_label(field, value)}
                end

              # reserve_appearances/5 admitted every widget's complete display
              # bytes before this allocation, including password grapheme masks.
              {:ok, text} = text

              lines =
                if cells,
                  do: String.graphemes(text),
                  else: String.split(String.replace(text, "\r\n", "\n"), "\n")

              max_width =
                Enum.map(lines, &Font.text_width(&1, font, 1.0)) |> Enum.max(fn -> 0 end)

              size =
                min(
                  12.0,
                  min(
                    (height - 4) / if(cells, do: 1.2, else: max(length(lines) * 1.2, 1)),
                    (width - 4) / ((cells || 1) * max(max_width, 0.001))
                  )
                )

              cond do
                size <= 0 ->
                  {:halt, error(:unsupported_form, "widget is too small to draw an appearance")}

                not Enum.all?(lines, &Font.covers_shaping_input?(font, &1)) ->
                  {:halt,
                   error(
                     :unsupported_form,
                     "value contains glyphs unsupported by the bundled appearance font"
                   )}

                true ->
                  line_count = length(lines)

                  boxes =
                    lines
                    |> Enum.with_index()
                    |> Enum.reject(fn {line, _index} -> line == "" end)
                    |> Enum.map(fn {line, index} ->
                      %{
                        type: :text,
                        fitted_editor: widget.source_editor != nil and widget.rotation == 0,
                        text: line,
                        x: text_x(field, line, index, line_count, font, size, width, cells),
                        y: height - 2 - size - if(cells, do: 0, else: index * size * 1.2),
                        font_size: size,
                        font: Font.pdf_name(font),
                        font_face: font,
                        color: {0, 0, 0}
                      }
                    end)

                  frame = %{size: {width, height}, boxes: boxes}
                  {:cont, {:ok, [rotate_frame(frame, widget.rotation) | pages]}}
              end
            end)
            |> case do
              {:ok, pages} -> {:ok, Enum.reverse(pages)}
              failure -> failure
            end
          else
            _ -> error(:unsupported_form, "bundled appearance font could not be loaded")
          end
        end
      end
    end
  end

  defp prepare_list_box_appearances(field, value, appearance) do
    with {:ok, registry} <- Font.load_registry(system_font_discovery: false),
         {:ok, _, font} <- Font.resolve("DejaVu Sans", 400, :normal, registry) do
      Enum.reduce_while(field.widgets, {:ok, []}, fn widget, {:ok, frames} ->
        source? =
          appearance == :source and not is_nil(widget.source_editor) and widget.rotation == 0

        {width, height} = appearance_size(widget)
        widget = %{widget | rect: [0, 0, width, height]}

        with {:ok, editor} <-
               NativeElixirPdfUtilities.Validators.ListBoxAppearanceValidator.prepare_editor(
                 field,
                 widget,
                 font,
                 source?
               ),
             {:ok, frame} <-
               NativeElixirPdfUtilities.Validators.FormAppearanceValidator.appearance(
                 field,
                 editor,
                 value
               ) do
          {:cont, {:ok, [rotate_frame(frame, widget.rotation) | frames]}}
        else
          error -> {:halt, error}
        end
      end)
      |> case do
        {:ok, frames} -> {:ok, Enum.reverse(frames)}
        error -> error
      end
    end
  end

  defp comb?(field), do: field.type == :text and (field.flags &&& 16_777_216) != 0

  defp editable_choice?(field), do: field.type == :choice and (field.flags &&& 262_144) != 0

  defp combo_label(field, value) do
    labels =
      field.choices
      |> Enum.filter(&(&1.value in List.wrap(value)))
      |> Enum.map_join("\n", & &1.label)

    if editable_choice?(field) do
      case Enum.find(field.choices, &(&1.value == value)) do
        nil -> value || ""
        choice -> choice.label
      end
    else
      labels
    end
  end

  @doc "Resolves single-line widget values and their local frame without modifying a field."
  @spec preview_frame(PdfValidator.document(), map(), map(), integer()) ::
          {:ok, map()} | :unsupported | {:error, Diagnostics.detailed_error()}
  def preview_frame(document, field, widget, rotation) do
    comb = comb?(field)
    cells = if comb, do: field.effective["MaxLen"]

    text? =
      field.type == :text and (field.flags &&& (4096 ||| 8192 ||| 1_048_576 ||| 33_554_432)) == 0

    combo? = field.type == :choice and (field.flags &&& (131_072 ||| 2_097_152)) == 131_072

    with true <- text? or combo?,
         true <- not comb or (is_integer(cells) and cells > 0),
         true <- is_integer(widget.rotation) and rem(widget.rotation, 90) == 0,
         {:ok, value} <- field_value(field, field.value),
         {:ok, frame, _} <-
           annotation_frame(document, %{rotate: rotation}, widget.flags, widget.rect) do
      text = if combo?, do: combo_label(field, value), else: value
      local = rotate_frame(%{size: appearance_size(widget)}, widget.rotation)
      [left, bottom, _, _] = widget.rect
      origin = [1, 0, 0, 1, left, bottom]

      matrix =
        PdfValidator.multiply_matrices(
          origin,
          Map.get(local, :appearance_matrix, [1, 0, 0, 1, 0, 0])
        )

      matrix = if frame, do: PdfValidator.multiply_matrices(frame, matrix), else: matrix

      {:ok,
       %{
         size: local.size,
         matrix: matrix,
         text: text,
         cells: cells,
         alignment: Map.get(field.effective, "Q", 0)
       }}
    else
      false -> :unsupported
      error -> error
    end
  end

  defp appearance_size(%{rect: [left, bottom, right, top], rotation: rotation}) do
    width = right - left
    height = top - bottom
    if rem(rotation, 180) == 0, do: {width, height}, else: {height, width}
  end

  defp rotate_frame(%{size: {width, height}} = frame, rotation) do
    case Integer.mod(rotation, 360) do
      0 -> frame
      90 -> Map.put(frame, :appearance_matrix, [0, 1, -1, 0, height, 0])
      180 -> Map.put(frame, :appearance_matrix, [-1, 0, 0, -1, width, height])
      270 -> Map.put(frame, :appearance_matrix, [0, -1, 1, 0, 0, width])
    end
  end

  defp text_x(field, line, index, line_count, font, size, width, cells) do
    alignment = Map.get(field.effective, "Q", 0)
    text_width = Font.text_width(line, font, size)

    if cells do
      unused = cells - line_count

      start =
        case alignment do
          0 -> 0
          1 -> div(unused, 2)
          2 -> unused
        end

      cell_width = width / cells
      (start + index + 0.5) * cell_width - text_width / 2
    else
      case alignment do
        0 -> 2.0
        1 -> (width - text_width) / 2
        2 -> width - 2.0 - text_width
      end
    end
  end

  # The same screen policy governs widgets and ordered static native appearances.
  defp hidden_flags(flags), do: (flags &&& (2 ||| 32)) != 0

  defp error(reason, message), do: Diagnostics.error(:forms, reason, message)
end
