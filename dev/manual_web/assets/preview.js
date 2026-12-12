// Render PDFs and PNGs without evaluating the user's source markup.
const find = selector => document.querySelector(selector);
const stage = find(".stage");
const download = find(".download");
const open = find(".open");
const assets = "/assets/build/";
let task, painting, url, doc, picture, page, zoom, original, revision = 0;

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
  task = painting = doc = picture = url = original = null;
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
  doc = picture = null;
}

export async function preview(blob, filename, live = false, input = false) {
  if (input && original === blob) return;
  clearPreview();
  const current = revision;
  const format = filename.split(".").pop().toUpperCase();
  find(".details").textContent = Math.ceil(blob.size / 1024) + " KB";
  if (input) {
    original = blob;
    find(".output-title").textContent = "Original";
  } else {
    url = URL.createObjectURL(blob);
    download.href = open.href = url;
    download.download = filename;
    download.removeAttribute("aria-disabled");
    find(".download span").textContent = "Download " + format;
    status(live ? "Live" : "Ready", "ready");
    if (format === "ZIP") {
      stage.append(download.cloneNode(true));
      return;
    }
    open.hidden = false;
  }
  try {
    if (format === "PNG") {
      const image = new Image();
      image.src = url;
      image.alt = "Converted PNG";
      await image.decode();
      if (current !== revision) return;
      picture = image;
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
      find(".pagination").hidden = false;
    }
    find(".zoom").hidden = false;
    paint();
  } catch (error) {
    if (current === revision) unavailable();
  }
}

async function paint() {
  if ((!doc && !picture) || !stage.clientWidth) return;
  painting?.cancel();
  const current = ++revision;
  try {
    const sheet = doc && await doc.getPage(page);
    if (current !== revision) return;
    const bounds = sheet ? sheet.getViewport({ scale: 1 }) : picture;
    const padding = stage.clientWidth < 420 ? 28 : 48;
    const fit = Math.min((stage.clientWidth - padding) / bounds.width, (stage.clientHeight - padding) / bounds.height);
    const scale = Math.max(0.01, fit * zoom);
    const width = bounds.width * scale;
    const height = bounds.height * scale;
    const element = picture || document.createElement("canvas");
    element.style.width = width + "px";
    element.style.height = height + "px";
    if (sheet) {
      find(".page").textContent = page + " / " + doc.numPages;
      find(".prev").disabled = page === 1;
      find(".next").disabled = page === doc.numPages;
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
  if (!doc || page + delta < 1 || page + delta > doc.numPages) return;
  page += delta;
  stage.scrollTo(0, 0);
  paint();
}

find(".prev").onclick = () => turn(-1);
find(".next").onclick = () => turn(1);
find(".minus").onclick = () => { zoom -= 0.25; paint(); };
find(".plus").onclick = () => { zoom += 0.25; paint(); };
find(".fit").onclick = () => { zoom = 1; paint(); };
new ResizeObserver(paint).observe(stage);
