import { examples } from "./editor.js";
import { createElement, FileText, UploadCloud, ArrowUp, ArrowDown, X } from "lucide";

async function sample(name, html = examples[name], signal) {
  const source = new FormData();
  source.set("html", html);
  source.set("page_size", "a4");
  source.set("orientation", "portrait");
  source.set("margin", "0");
  source.set("outlines_mode", "headings");
  const result = await fetch("/html-to-pdf", { method: "POST", body: source, signal });
  if (!result.ok) throw new Error("Could not create the sample PDF.");
  return new File([await result.blob()], name + ".pdf", { type: "application/pdf" });
}

export async function sampleQuotes(form, signal) {
  const revised = examples.quote
    .replace("<td>4</td><td>$800</td>", "<td>3</td><td>$600</td>")
    .replace("$1,500", "$1,300");
  const files = await Promise.all([
    sample("quote", examples.quote, signal),
    sample("revised-quote", revised, signal),
  ]);
  if (signal.aborted) return;
  for (const [index, input] of [form.elements.original, form.elements.revised].entries()) {
    const data = new DataTransfer();
    data.items.add(files[index]);
    input.files = data.files;
    input.dispatchEvent(new Event("change", { bubbles: true }));
  }
  form.dispatchEvent(new Event("input", { bubbles: true }));
}

function fileButton(label, icon, action) {
  const button = document.createElement("button");
  button.type = "button";
  button.title = label;
  button.className = "icon";
  button.setAttribute("aria-label", label);
  button.append(createElement(icon));
  button.onclick = action;
  return button;
}

// Keep actual File objects in the form so switching operations works on touch devices.
export function filePicker(input, group, notify) {
  const label = input.closest("label");
  const pdf = input.name === "pdf" || input.multiple;
  const picker = document.createElement("div");
  const list = document.createElement("div");
  label.replaceWith(picker);
  label.className = "drop";
  label.replaceChildren(createElement(UploadCloud), pdf ? (input.multiple ? "Choose PDFs" : "Choose PDF") : label.textContent.trim(), input);
  picker.append(label, list);

  function change(files) {
    const data = new DataTransfer();
    for (const file of files) data.items.add(file);
    input.files = data.files;
    input.dispatchEvent(new Event("input", { bubbles: true }));
    refresh();
  }

  function refresh() {
    list.replaceChildren();
    const files = [...input.files];
    for (const [index, file] of files.entries()) {
      const row = document.createElement("div");
      row.className = "file";
      const name = document.createElement("span");
      name.textContent = file.name;
      row.append(createElement(FileText), name);
      function move(delta) {
        files.splice(index + delta, 0, ...files.splice(index, 1));
        change(files);
      }
      if (index > 0) row.append(fileButton("Move up", ArrowUp, () => move(-1)));
      if (index < files.length - 1) row.append(fileButton("Move down", ArrowDown, () => move(1)));
      row.append(fileButton("Remove " + file.name, X, () => change(files.filter(f => f !== file))));
      list.append(row);
    }
  }

  let previous = [];
  input.onclick = () => { previous = [...input.files]; };
  input.onchange = () => input.multiple ? change([...previous, ...input.files]) : refresh();
  label.ondragover = event => { event.preventDefault(); label.classList.add("drag"); };
  label.ondragleave = () => label.classList.remove("drag");
  label.ondrop = event => {
    event.preventDefault();
    label.classList.remove("drag");
    const files = [...event.dataTransfer.files];
    if (files.length) change(input.multiple ? [...input.files, ...files] : files.slice(0, 1));
  };
  if (pdf) {
    const button = document.createElement("button");
    button.type = "button";
    button.className = "sample";
    button.textContent = input.multiple ? "Try sample PDFs" : "Try a sample PDF";
    button.onclick = async () => {
      button.disabled = true;
      const names = input.multiple ? ["quote", "schedule"] : [group === "forms" ? "brief" : "schedule"];
      try {
        const files = await Promise.all(names.map(name => sample(name)));
        if (picker.isConnected && !picker.closest("[hidden]")) change(files);
      } catch (error) {
        notify(error.message);
      } finally {
        button.disabled = false;
      }
    };
    picker.append(button);
  }
  return refresh;
}

// Read only when the selected file changes. Keep edits made while the upload is in flight.
export function metadataEditor(form) {
  const pdf = form.elements.pdf;
  const fields = form.querySelectorAll(".metadata input[type=text]");
  const hint = form.closest("section").querySelector("p");
  const initial = hint.textContent;
  const edited = new Set();
  let request;

  function clear() {
    request?.abort();
    edited.clear();
    hint.textContent = initial;
    for (const field of fields) {
      field.value = "";
      form.elements["remove_" + field.name].checked = false;
    }
  }

  form.addEventListener("reset", clear);
  form.addEventListener("input", event => {
    if (event.target.type === "text") edited.add(event.target);
  });
  form.addEventListener("formdata", event => {
    // Leave untouched fields out of the patch, including dates with timezone offsets.
    for (const field of fields) {
      if (!edited.has(field)) event.formData.delete(field.name);
    }
  });

  pdf.oninput = async () => {
    clear();
    const file = pdf.files[0];
    if (!file) return;
    request = new AbortController();
    const { signal } = request;
    const body = new FormData();
    body.set("pdf", file);
    hint.textContent = "Reading metadata…";
    try {
      const response = await fetch("/info", {
        method: "POST", headers: { Accept: "application/json" }, body, signal,
      });
      if (!response.ok) throw new Error();
      const metadata = await response.json();
      if (signal.aborted) return;
      for (const field of fields) {
        if (!edited.has(field)) field.value = metadata[field.name] ?? "";
      }
      hint.textContent = "Empty fields keep their current value. Select Remove to delete a field. Dates accept ISO 8601 or PDF date syntax.";
    } catch {
      if (!signal.aborted) hint.textContent = "Could not read metadata. You can still enter changes manually.";
    }
  };
}
