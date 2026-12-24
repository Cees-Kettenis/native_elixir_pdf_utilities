defmodule NativeElixirPdfUtilities.Render.Image do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Render.Png
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, RenderImageValidator}

  @doc false
  @spec paint(map(), map() | NativeElixirPdfUtilities.Pdf.Reader.value()) ::
          {:ok, iodata()} | {:error, Diagnostics.detailed_error()}
  def paint(context, input) do
    with {:ok, image, mask} <- RenderImageValidator.prepare(context, input),
         {:ok, image, mask, transform} <- sampled(context, image, mask) do
      artwork = raster(image)

      result =
        cond do
          image.stencil ->
            masked(context, artwork, ~s(<rect width="1" height="1" fill="#{context.fill}"/>))

          is_nil(mask) ->
            artwork

          true ->
            mask =
              case mask do
                %{ranges: ranges} -> color_key(image, ranges)
                mask -> mask
              end

            masked(context, raster(mask), artwork)
        end

      if transform,
        do: {:ok, [~s(<g transform="#{transform}">), result, "</g>"]},
        else: {:ok, result}
    end
  end

  # Filter axis-aligned byte samples on the device grid. Rotated images,
  # palettes and hard masks still go directly to the SVG rasterizer.
  defp sampled(context, image, mask) do
    matrix = context[:device] && PdfValidator.multiply_matrices(context.device, context.matrix)
    original = {:ok, image, mask, nil}

    with [w, b, c, h, x, y] when b == 0 and c == 0 and w >= 1 and h <= -1 <- matrix,
         true <-
           image.depth == 8 and not image.jpeg and is_nil(image.palette) and
             image.channels in [1, 3],
         true <-
           is_nil(mask) or
             (match?(%{depth: 8, jpeg: false}, mask) and mask.width == image.width and
                mask.height == image.height) do
      left = floor(x)
      top = floor(y + h)
      width = ceil(x + w) - left
      height = ceil(y) - top
      shrink = width <= image.width and height <= image.height
      grow = width >= image.width and height >= image.height

      # Preserve 1:1 samples. For mixed-axis scaling resvg can paint the
      # image in a single pass without repeating entire source rows.
      if shrink == grow do
        original
      else
        # Retain the full image's sampling phase even when a region or sheet
        # cell exposes only part of it. Materialize only the visible pixels.
        {vx, vy, vw, vh} = context.viewport
        xs = max(vx - left, 0)..min(vx + vw - left - 1, width - 1)//1
        ys = max(vy - top, 0)..min(vy + vh - top - 1, height - 1)//1
        cols = Range.size(xs)
        rows = Range.size(ys)

        case RenderImageValidator.admit_sampling(context, cols, rows, mask) do
          :direct ->
            original

          :ok ->
            dx = (left + xs.first - x) / w
            dy = (top + ys.first + rows - y) / h
            transform = ~s|translate(#{dx} #{dy}) scale(#{cols / w} #{-rows / h})|

            {:ok, resize(image, width, height, xs, ys),
             mask && resize(mask, width, height, xs, ys), transform}

          error ->
            error
        end
      end
    else
      _ -> original
    end
  end

  defp resize(image, width, height, xs, ys) do
    # Match Poppler's image sampling convention. Average shrinking cells,
    # use bilinear interpolation for modest enlargements, and retain hard
    # edges at large zoom factors unless Interpolate was requested.
    data =
      cond do
        width < image.width or height < image.height ->
          average(image, width, height, xs, ys)

        image.interpolate or (width < 4 * image.width and height < 4 * image.height) ->
          bilinear(image, width, height, xs, ys)

        true ->
          replicate(image, width, height, xs, ys)
      end

    %{
      image
      | width: Range.size(xs),
        height: Range.size(ys),
        data: data,
        row_bytes: image.channels * Range.size(xs)
    }
  end

  defp average(image, width, height, xs, ys) do
    %{data: data, channels: n, row_bytes: stride, width: source_width} = image

    for y <- ys, into: <<>> do
      top = div(y * image.height, height)
      bottom = div((y + 1) * image.height, height)

      for i <- (xs.first * n)..((xs.last + 1) * n - 1), into: <<>> do
        x = div(i, n)
        c = rem(i, n)
        left = div(x * source_width, width)
        right = div((x + 1) * source_width, width)
        count = (right - left) * (bottom - top)

        if count == 1 do
          <<:binary.at(data, top * stride + left * n + c)>>
        else
          sum =
            for sy <- top..(bottom - 1), sx <- left..(right - 1), reduce: 0 do
              total -> total + :binary.at(data, sy * stride + sx * n + c)
            end

          <<div(sum, count)>>
        end
      end
    end
  end

  defp bilinear(image, width, height, xs, ys) do
    %{data: data, channels: n, row_bytes: stride, width: source_width} = image

    for y <- ys, into: <<>> do
      top = div(y * image.height, height)
      offset = top * stride
      next = min(top + 1, image.height - 1) * stride
      dy = rem(y * image.height, height)

      for i <- (xs.first * n)..((xs.last + 1) * n - 1), into: <<>> do
        x = div(i, n)
        c = rem(i, n)
        left = div(x * source_width, width)
        right = min(left + 1, source_width - 1) * n + c
        dx = rem(x * source_width, width)
        first = left * n + c

        a =
          :binary.at(data, offset + first) * (width - dx) +
            :binary.at(data, offset + right) * dx

        b =
          :binary.at(data, next + first) * (width - dx) +
            :binary.at(data, next + right) * dx

        <<div(a * (height - dy) + b * dy, width * height)>>
      end
    end
  end

  defp replicate(image, width, height, xs, ys) do
    n = image.channels

    first = div((ys.first + 1) * image.height - 1, height)
    last = div((ys.last + 1) * image.height - 1, height)

    for y <- first..last, into: <<>> do
      row =
        for x <- xs, into: <<>> do
          source = div((x + 1) * image.width - 1, width)
          binary_part(image.data, y * image.row_bytes + source * n, n)
        end

      start = max(div(y * height, image.height), ys.first)
      stop = min(div((y + 1) * height, image.height), ys.last + 1)
      :binary.copy(row, stop - start)
    end
  end

  defp masked(context, mask, paint) do
    id = "img#{context.id}_mask"

    [
      ~s(<defs><mask id="#{id}" maskUnits="userSpaceOnUse" x="0" y="0" width="1" height="1" color-interpolation="sRGB">),
      mask,
      ~s|</mask></defs><g mask="url(##{id})">|,
      paint,
      "</g>"
    ]
  end

  # PDF keys test the original encoded sample values, before Decode and palette lookup.
  defp color_key(image, ranges) do
    depth = image.depth
    bits = depth * image.channels
    stride = image.row_bytes
    row_bits = image.width * bits

    data =
      for <<row::binary-size(^stride) <- image.data>>, into: <<>> do
        <<samples::bitstring-size(^row_bits), _::bitstring>> = row

        for <<pixel::bitstring-size(^bits) <- samples>>, into: <<>> do
          transparent =
            Enum.reduce_while(ranges, pixel, fn [low, high],
                                                <<value::size(^depth), tail::bitstring>> ->
              if value in low..high, do: {:cont, tail}, else: {:halt, false}
            end)

          if transparent, do: <<0>>, else: <<255>>
        end
      end

    %{
      image
      | channels: 1,
        depth: 8,
        invert: false,
        palette: nil,
        data: data,
        row_bytes: image.width
    }
  end

  defp raster(image) do
    {type, data} = if image.jpeg, do: {"jpeg", image.data}, else: {"png", png(image)}
    sampling = if image.interpolate, do: "smooth", else: "optimizeSpeed"

    [
      ~s|<image width="1" height="1" preserveAspectRatio="none" transform="translate(0 1) scale(1 -1)" image-rendering="#{sampling}" href="data:image/#{type};base64,|,
      Base.encode64(data),
      ~s("/>)
    ]
  end

  # PDF and PNG both use big-endian samples with byte-aligned scanlines.
  defp png(image) do
    data =
      if image.invert, do: for(<<b <- image.data>>, into: <<>>, do: <<255 - b>>), else: image.data

    {type, stride, data} =
      cond do
        image.channels == 4 ->
          rgb =
            for <<c, m, y, k <- data>>, into: <<>> do
              <<div((255 - c) * (255 - k) + 127, 255), div((255 - m) * (255 - k) + 127, 255),
                div((255 - y) * (255 - k) + 127, 255)>>
            end

          {2, 3 * image.width, rgb}

        image.palette ->
          {3, image.row_bytes, data}

        true ->
          {image.channels - 1, image.row_bytes, data}
      end

    rows = for <<row::binary-size(^stride) <- data>>, do: [0, row]

    Png.encode(image.width, image.height, image.depth, type, image.palette, rows)
  end
end
