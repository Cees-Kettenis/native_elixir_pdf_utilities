import {
  createIcons, createElement, Menu, X, Moon, Sun, BookOpen, ArrowUpRight, CodeXml,
  Image, FileImage, Combine, Scissors, RotateCw, Stamp, TextCursorInput, Paperclip, Bookmark,
  FilePenLine, FileDiff, TextSearch, Info, Braces, FileJson, LayoutTemplate, ChevronDown,
  SlidersHorizontal, Download, Upload, Copy, RotateCcw, Play, Eye, Minus, Plus,
  Maximize, Minimize, ChevronLeft, ChevronRight, ExternalLink, FileText, Settings2,
} from "lucide";
import { examples, createEditor } from "./editor.js";
import { filePicker, sampleQuotes, metadataEditor } from "./files.js";
import { clearPreview, preview, placeholder, message, status } from "./preview.js";

const icons = { Menu, X, Moon, BookOpen, ArrowUpRight, CodeXml, Image, FileImage, Combine, Scissors,
  RotateCw, Stamp, TextCursorInput, Paperclip, Bookmark, FilePenLine, FileDiff, TextSearch, Info,
  Braces, FileJson, LayoutTemplate, ChevronDown, SlidersHorizontal, Download, Upload,
  Copy, RotateCcw, Play, Eye, Minus, Plus, Maximize, ChevronLeft, ChevronRight, ExternalLink };
createIcons({ icons, nameAttr: "data-icon", attrs: { "aria-hidden": "true" } });

const $ = selector => document.querySelector(selector);
const tools = [...document.querySelectorAll(".options section")];
const links = [...document.querySelectorAll("#tools a[href^='#']")];
const template = $(".template select");
const dialog = $("dialog");
const refreshFiles = new Map();
const drafts = new Map();
let tool, form, editor, source, example, timer, request, notice;
let auto = true;

function notify(text) {
  clearTimeout(notice);
  $(".toast").textContent = text;
  notice = setTimeout(() => { $(".toast").textContent = ""; }, 2500);
}

function pane(name) {
  $(".panels").dataset.active = name;
  for (const button of document.querySelectorAll(".tabs button")) {
    button.setAttribute("aria-pressed", button.dataset.pane === name);
  }
  editor?.requestMeasure();
}

function menu(show) {
  document.body.classList.toggle("menu-open", show);
  $(".menu").setAttribute("aria-expanded", show);
  $("main").inert = show;
  $(".masthead").inert = show;
  if (show) $(".close-menu").focus();
  else if ($(".menu").offsetWidth) $(".menu").focus();
}

function expand(show) {
  $(".output").classList.toggle("expanded", show);
  const button = $(".expand");
  button.replaceChildren(createElement(show ? Minimize : Maximize));
  button.title = show ? "Exit expanded view" : "Expand preview";
  button.setAttribute("aria-label", button.title);
  for (const selector of ["#tools", ".masthead", ".toolbar", ".tabs", ".input"]) $(selector).inert = show;
}

$(".menu").onclick = () => menu(true);
$(".shade").onclick = $(".close-menu").onclick = () => menu(false);
$(".expand").onclick = () => expand(!$(".output").classList.contains("expanded"));
document.addEventListener("keydown", event => {
  if (event.key !== "Escape" || dialog.open) return;
  if (document.body.classList.contains("menu-open")) menu(false);
  if ($(".output").classList.contains("expanded")) expand(false);
});
matchMedia("(max-width: 1100px)").onchange = () => {
  if (document.body.classList.contains("menu-open")) menu(false);
};
for (const button of document.querySelectorAll(".tabs button")) button.onclick = () => pane(button.dataset.pane);
for (const link of links) link.onclick = () => menu(false);

function theme(dark) {
  document.body.classList.toggle("dark", dark);
  $(".theme").replaceChildren(createElement(dark ? Sun : Moon));
  $(".theme").setAttribute("aria-pressed", dark);
}
$(".theme").onclick = () => {
  const dark = !document.body.classList.contains("dark");
  theme(dark);
  try { localStorage.setItem("dark", String(dark)); } catch {}
};
try { theme(localStorage.getItem("dark") === "true"); } catch {}

async function copy(text) {
  try {
    await navigator.clipboard.writeText(text);
    notify("Copied to clipboard");
  } catch {
    const field = document.createElement("textarea");
    field.value = text;
    document.body.append(field);
    field.select();
    notify(document.execCommand("copy") ? "Copied to clipboard" : "Select the text to copy it.");
    field.remove();
  }
}
$(".copy").onclick = () => copy(source.value);
$(".copy-result").onclick = () => copy($(".stage pre").textContent);

function invalidate() {
  clearTimeout(timer);
  request?.abort();
  $(".run").disabled = false;
  $(".download").removeAttribute("href");
  $(".download").setAttribute("aria-disabled", "true");
  $(".open").hidden = true;
}

function changed() {
  invalidate();
  if (source) {
    drafts.set(example, source.value);
    $(".source-info").textContent = source.value.split("\n").length + " lines";
    status(auto ? "Updating" : "Edited");
    if (auto) timer = setTimeout(run, 500);
  } else {
    if (tool.id === "pdf-to-png") {
      const output = form.elements.output.value;
      $(".run span").textContent = output === "pages" ? "Render all pages" : "Render PNG";
      $(".download span").textContent = output === "pages" ? "Download ZIP" : "Download PNG";
      for (const field of form.querySelectorAll("[data-output]")) {
        field.hidden = !field.dataset.output.split(" ").includes(output);
        for (const input of field.querySelectorAll("input")) input.disabled = field.hidden;
      }
      form.elements.width.placeholder = output === "thumbnail" ? "200" : "1200";
    }
    if (tool.id === "compare") {
      $(".download").hidden = form.elements.output.value === "report";
      $("#compare .sample").hidden = Boolean(form.elements.original.files.length || form.elements.revised.files.length);
    }
    const file = form.elements.pdf?.files[0] ?? form.elements["pdfs[]"]?.files[0] ?? form.elements.original?.files[0];
    if (file) preview(file, "original.pdf", false, true, tool.id === "pdf-to-png" ? form.elements.page : null);
    else placeholder(createElement(FileText), "Run the tool to see your result here");
  }
}

$("#compare .sample").onclick = async event => {
  invalidate();
  const button = event.currentTarget;
  const controller = new AbortController();
  request = controller;
  button.disabled = true;
  button.textContent = "Preparing quotes…";
  try {
    await sampleQuotes(form, controller.signal);
  } catch (error) {
    if (!controller.signal.aborted) notify(error.message);
  } finally {
    button.disabled = false;
    button.textContent = "Try sample quotes";
  }
};

async function run() {
  invalidate();
  if (!form.checkValidity()) {
    if (source && !dialog.open) $(".setup").click();
    form.reportValidity();
    return;
  }
  clearPreview();
  const controller = new AbortController();
  request = controller;
  const { signal } = controller;
  $(".run").disabled = true;
  status("Working");
  try {
    const response = await fetch(form.action, { method: "POST", body: new FormData(form), signal });
    const type = response.headers.get("content-type") || "";
    if (type.startsWith("text/html")) {
      const body = new DOMParser().parseFromString(await response.text(), "text/html");
      if (signal.aborted) return;
      message(body.querySelector("pre")?.textContent || "Check the input and try again.",
        response.ok ? body.title : "Operation failed", !response.ok);
    } else if (response.ok && /^(application\/(pdf|zip)|image\/png)/.test(type)) {
      const blob = await response.blob();
      if (signal.aborted) return;
      const filename = response.headers.get("content-disposition").match(/filename="([^"]+)"/)[1];
      await preview(blob, filename, source && auto);
    } else {
      throw new Error("Unexpected response");
    }
  } catch (error) {
    if (!signal.aborted) message("Check your connection and try again.", "Request failed", true);
  } finally {
    if (!signal.aborted) $(".run").disabled = false;
  }
}

function submit() {
  if (form.checkValidity()) pane("output");
  run();
}
$(".run").onclick = submit;
document.addEventListener("keydown", event => {
  if ((event.ctrlKey || event.metaKey) && event.key === "Enter" && !dialog.open && !$(".run").disabled) {
    event.preventDefault();
    submit();
  }
});

function loadExample() {
  example = tool.id === "html" ? template.value : "svg";
  source.value = drafts.get(example) ?? examples[example];
  editor?.destroy();
  editor = createEditor($("#editor"), source.value, source.name.toUpperCase(), value => {
    source.value = value;
    changed();
  });
  changed();
  if (auto) run();
  else pane("input");
}
template.onchange = loadExample;
$(".upload").onclick = () => form.querySelector("input[type=file]").click();
$(".reset").onclick = () => {
  if (source && source.value !== examples[example] && !confirm("Discard changes to this example?")) return;
  form.reset();
  for (const details of form.querySelectorAll("details")) details.open = false;
  if (source) {
    drafts.delete(example);
    loadExample();
  } else {
    for (const input of form.querySelectorAll("input[type=file]")) refreshFiles.get(input)();
    changed();
  }
};

// Keep the controls in their form for native validation and multipart submission.
$(".setup").onclick = () => {
  $(".settings").append(tool);
  dialog.showModal();
};
$(".done").onclick = () => { if (form.reportValidity()) dialog.close(); };
$(".close").onclick = () => dialog.close();
dialog.onclick = event => {
  if (event.target === dialog) dialog.close();
};
dialog.onclose = () => {
  const settings = $(".settings section");
  if (settings) $(".options").append(settings);
  editor?.requestMeasure();
};

const live = document.createElement("label");
live.className = "live";
live.innerHTML = 'Auto-preview <input type="checkbox" role="switch" checked>';
$(".input .foot").append(live);
live.onchange = () => {
  auto = live.querySelector("input").checked;
  $(".run").hidden = auto;
  if (auto) run();
  else { clearTimeout(timer); status("Manual"); }
};

function activate(selected) {
  invalidate();
  clearPreview();
  form = selected;
  for (const other of tool.querySelectorAll("form")) other.hidden = other !== form;
  $(".run span").textContent = form.querySelector("button:not([type=button])").textContent;
  $(".run").hidden = Boolean(source && auto);
  const path = form.getAttribute("action");
  $(".download").hidden = ["/forms", "/attachments", "/outlines", "/outlines/detect", "/text", "/info", "/tokenize"].includes(path);
  $(".download span").textContent = "Download " + (tool.id === "split" ? "ZIP" : tool.id.endsWith("-to-png") ? "PNG" : "PDF");
  if (source) loadExample();
  else changed();
}

for (const section of tools) {
  const forms = [...section.querySelectorAll("form")];
  if (forms.length > 1) {
    const label = document.createElement("label");
    label.textContent = "Operation";
    const select = document.createElement("select");
    for (const item of forms) select.add(new Option(item.querySelector("h3").textContent));
    label.append(select);
    section.querySelector("h2").after(label);
    select.onchange = () => {
      const next = forms[select.selectedIndex];
      next.elements.pdf.files = form.elements.pdf.files;
      refreshFiles.get(next.elements.pdf)();
      activate(next);
    };
  }
  for (const item of forms) {
    item.onsubmit = event => { event.preventDefault(); submit(); };
    for (const file of item.querySelectorAll("input[type=file]")) {
      if (["html_file", "svg_file"].includes(file.name)) {
        file.onchange = async () => {
          const selected = file.files[0];
          file.value = "";
          if (!selected) return;
          const active = editor;
          const text = await selected.text();
          if (active === editor) editor.dispatch({ changes: { from: 0, to: editor.state.doc.length, insert: text } });
        };
      } else refreshFiles.set(file, filePicker(file, section.id, notify));
    }
    item.oninput = event => {
      if (item === form && !["html_file", "svg_file"].includes(event.target.name)) changed();
    };
  }
}

function route() {
  if (dialog.open) dialog.close();
  if ($(".output").classList.contains("expanded")) expand(false);
  tool = tools.find(section => "#" + section.id === location.hash) || tools[0];
  for (const section of tools) section.hidden = section !== tool;
  for (const link of links) {
    if (link.hash === "#" + tool.id) link.setAttribute("aria-current", "page");
    else link.removeAttribute("aria-current");
  }
  const title = $("#tools [aria-current]").textContent;
  $("h1").textContent = title;
  document.title = title + " · PDF Playground";
  editor?.destroy();
  editor = null;
  source = tool.querySelector("textarea[name=html], textarea[name=svg]");
  $(".template").hidden = tool.id !== "html";
  $(".setup").hidden = $(".copy").hidden = $(".upload").hidden = live.hidden = !source;
  $("#editor").hidden = !source;
  $(".options").hidden = !!source;
  $(".source-info").textContent = "";
  $(".editor-title").replaceChildren(createElement(source ? CodeXml : Settings2), source ? source.name.toUpperCase() + " editor" : "Options");
  $(".tabs button").textContent = source ? "Editor" : "Options";
  $(".options").scrollTop = 0;
  pane(source ? "output" : "input");
  activate(tool.querySelector("form:not([hidden])"));
}

metadataEditor($("#metadata form"));
document.body.classList.add("ready");
window.addEventListener("hashchange", route);
route();
