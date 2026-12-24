defmodule NativeElixirPdfUtilities.Render.Shading do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Render.Graphics
  alias NativeElixirPdfUtilities.Validators.RenderShadingValidator

  @doc false
  @spec paint(map(), map(), map()) :: {:ok, iodata()} | {:error, Diagnostics.detailed_error()}
  def paint(context, instruction, graphics) do
    with {:ok, shading} <- RenderShadingValidator.prepare(context, instruction, graphics.matrix) do
      id = "shade#{context.id}"
      {x, y, right, top} = shading.bounds
      {start?, end?} = shading.extend

      {tag, attributes} =
        case shading.coords do
          [x1, y1, x2, y2] ->
            {"linearGradient", ~s(x1="#{x1}" y1="#{y1}" x2="#{x2}" y2="#{y2}")}

          [fx, fy, _, cx, cy, radius] ->
            {"radialGradient", ~s(fx="#{fx}" fy="#{fy}" cx="#{cx}" cy="#{cy}" r="#{radius}")}
        end

      # SVG extends the endpoints by default. A coincident transparent stop
      # leaves the area beyond a non-extended end unpainted.
      stops =
        Enum.map(shading.stops, fn {offset, color} ->
          ~s(<stop offset="#{offset}" stop-color="#{Graphics.color(color)}"/>)
        end)

      {:ok,
       [
         ~s(<defs><#{tag} id="#{id}" gradientUnits="userSpaceOnUse" #{attributes}>),
         if(start? or tag == "radialGradient",
           do: [],
           else: ~s(<stop offset="0" stop-opacity="0"/>)
         ),
         stops,
         if(end?, do: [], else: ~s(<stop offset="1" stop-opacity="0"/>)),
         "</#{tag}></defs>",
         ~s|<rect x="#{x}" y="#{y}" width="#{right - x}" height="#{top - y}" fill="url(##{id})" fill-opacity="#{graphics.fill_opacity}"/>|
       ]}
    end
  end
end
