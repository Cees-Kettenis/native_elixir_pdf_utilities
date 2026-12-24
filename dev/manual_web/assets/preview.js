// Render PDFs and PNGs without evaluating the user's source markup.
const find = selector => document.querySelector(selector);
const stage = find(".stage");
const download = find(".download");
const open = find(".open");
const assets = "/assets/build/";
let task, painting, url, doc, picture, page, zoom, original, pageField, revision = 0;
let images, pageUrl, sizeLabel;

export function status(message, state = "") {
  const label = find(".status");
  label.className = "status " + state;
  label.textContent = message;
}

export function clearPreview() {
  revision++;
  painting?.cancel();
  task?.destroy();
  if (url) URL.revokeObjectURL(url);
  if (pageUrl) URL.revokeObjectURL(pageUrl);
  images = pageUrl = null;
  task = painting = doc = picture = url = original = pageField = null;
  page = 1;
  zoom = 1;
  stage.replaceChildren();
  stage.classList.remove("message");
  stage.scrollTo(0, 0);
  find(".details").textContent = "";
  find(".output-title").textContent = "Preview";
  for (const selector of [".zoom", ".pagination", ".open", ".copy-result"]) find(selector).hidden = true;
  download.removeAttribute("href");
  download.setAttribute("aria-disabled", "true");
  status("");
}

export function message(text, title, error = false) {
  clearPreview();
  find(".output-title").textContent = title;
  stage.classList.add("message");
  const pre = document.createElement("pre");
  pre.textContent = text;
  stage.append(pre);
  find(".copy-result").hidden = false;
  status(error ? "Error" : "Ready", error ? "error" : "ready");
}

export function placeholder(icon, text) {
  clearPreview();
  const hint = document.createElement("div");
  hint.className = "hint";
  hint.append(icon, text);
  stage.append(hint);
}

function unavailable() {
  stage.textContent = original ? "No preview for this file. You can still run the tool." :
    "Preview unavailable. Open or download the file to view it.";
  find(".zoom").hidden = true;
  find(".pagination").hidden = true;
  doc = picture = images = null;
}

// The PDF preview endpoint stores each PNG without ZIP compression. Read only
// its local file headers and keep slices of the original download for paging.
async function pageImages(archive) {
  const pages = [];
  let offset = 0;
  while (offset < archive.size) {
    const header = new DataView(await archive.slice(offset, offset + 30).arrayBuffer());
    const signature = header.getUint32(0, true);
    if (signature === 0x02014b50 && pages.length) return pages;
    if (signature !== 0x04034b50 || header.getUint16(6, true) & 9 || header.getUint16(8, true) !== 0) break;
    const length = header.getUint32(18, true);
    offset += 30 + header.getUint16(26, true) + header.getUint16(28, true);
    if (!length || offset + length > archive.size) break;
    pages.push(archive.slice(offset, offset + length, "image/png"));
    offset += length;
  }
  throw new Error("Invalid page archive");
}

function requestedPage() {
  const selected = pageField?.valueAsNumber;
  return !pageField?.disabled && Number.isInteger(selected) && selected >= 1 && selected <= doc.numPages ? selected : page;
}

export async function preview(blob, filename, live = false, input = false, selection = null) {
  if (input && original === blob) {
    if (doc && requestedPage() !== page) turn(requestedPage() - page);
    return;
  }
  clearPreview();
  const current = revision;
  const format = filename.split(".").pop().toUpperCase();
  sizeLabel = Math.ceil(blob.size / 1024) + " KB";
  find(".details").textContent = sizeLabel;
  if (input) {
    original = blob;
    pageField = selection;
    find(".output-title").textContent = "Original";
  } else {
    url = URL.createObjectURL(blob);
    download.href = open.href = url;
    download.download = filename;
    download.removeAttribute("aria-disabled");
    find(".download span").textContent = "Download " + format;
    status(live ? "Live" : "Ready", "ready");
    if (format === "ZIP" && filename !== "pages.zip") {
      stage.append(download.cloneNode(true));
      return;
    }
    open.hidden = format === "ZIP";
  }
  try {
    if (format === "ZIP" || format === "PNG") {
      const pages = format === "ZIP" ? await pageImages(blob) : [blob];
      if (current !== revision) return;
      images = pages;
      find(".pagination").hidden = pages.length === 1;
    } else {
      const [pdf, data] = await Promise.all([import("pdfjs-dist/legacy/build/pdf.mjs"), blob.arrayBuffer()]);
      if (current !== revision) return;
      pdf.GlobalWorkerOptions.workerSrc = assets + "pdf.worker.mjs";
      task = pdf.getDocument({
        data, cMapUrl: assets + "cmaps/", cMapPacked: true,
        standardFontDataUrl: assets + "standard_fonts/",
        wasmUrl: assets + "wasm/", iccUrl: assets + "iccs/",
      });
      const loaded = await task.promise;
      if (current !== revision) return;
      doc = loaded;
      page = requestedPage();
      find(".pagination").hidden = false;
    }
    find(".zoom").hidden = false;
    paint();
  } catch (error) {
    if (current === revision) unavailable();
  }
}

async function paint() {
  if ((!doc && !images) || !stage.clientWidth) return;
  painting?.cancel();
  const current = ++revision;
  try {
    const count = doc?.numPages ?? images.length;
    find(".page").textContent = page + " / " + count;
    find(".prev").disabled = page === 1;
    find(".next").disabled = page === count;
    if (images && !picture) {
      if (pageUrl) URL.revokeObjectURL(pageUrl);
      const image = new Image();
      image.src = pageUrl = URL.createObjectURL(images[page - 1]);
      image.alt = "Converted PNG page " + page;
      await image.decode();
      if (current !== revision) return;
      picture = image;
      find(".details").textContent = image.naturalWidth + " × " + image.naturalHeight + " px · " + sizeLabel;
    }
    const sheet = doc && await doc.getPage(page);
    if (current !== revision) return;
    const bounds = sheet ? sheet.getViewport({ scale: 1 }) : { width: picture.naturalWidth, height: picture.naturalHeight };
    const padding = stage.clientWidth < 420 ? 28 : 48;
    const fit = Math.min((stage.clientWidth - padding) / bounds.width, (stage.clientHeight - padding) / bounds.height);
    const scale = Math.max(0.01, fit * zoom);
    const width = bounds.width * scale;
    const height = bounds.height * scale;
    const element = picture || document.createElement("canvas");
    element.style.width = width + "px";
    element.style.height = height + "px";
    if (sheet) {
      const density = Math.min(3, Math.max(2, devicePixelRatio), Math.sqrt(8e6 / (width * height)));
      const viewport = sheet.getViewport({ scale: scale * density });
      element.width = Math.ceil(viewport.width);
      element.height = Math.ceil(viewport.height);
      element.setAttribute("aria-label", "PDF page " + page);
      painting = sheet.render({ canvas: element, viewport });
      await painting.promise;
      if (current !== revision) return;
    }
    stage.replaceChildren(element);
    find(".fit").textContent = Math.round(zoom * 100) + "%";
    find(".minus").disabled = zoom <= 0.5;
    find(".plus").disabled = zoom >= 3;
  } catch (error) {
    if (current === revision) unavailable();
  }
}

function turn(delta) {
  const count = doc?.numPages ?? images?.length;
  if (!count || page + delta < 1 || page + delta > count) return;
  page += delta;
  picture = null;
  if (pageField && !pageField.disabled) pageField.value = page;
  stage.scrollTo(0, 0);
  paint();
}

find(".prev").onclick = () => turn(-1);
find(".next").onclick = () => turn(1);
find(".minus").onclick = () => { zoom -= 0.25; paint(); };
find(".plus").onclick = () => { zoom += 0.25; paint(); };
find(".fit").onclick = () => { zoom = 1; paint(); };
new ResizeObserver(paint).observe(stage);
