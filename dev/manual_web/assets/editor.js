import { EditorView, keymap, lineNumbers } from "@codemirror/view";
import { history, defaultKeymap, historyKeymap } from "@codemirror/commands";
import { foldEffect, foldGutter, syntaxHighlighting, HighlightStyle } from "@codemirror/language";
import { html } from "@codemirror/lang-html";
import { tags } from "@lezer/highlight";
import orbit from "./examples/orbit.html";
import quote from "./examples/quote.html";
import schedule from "./examples/schedule.html";
import brief from "./examples/brief.html";

export const examples = {
  orbit, quote, schedule, brief,
  blank: '<!doctype html>\n<html lang="en">\n<body>\n  <h1>Hello, world!</h1>\n</body>\n</html>',
  svg: orbit.slice(orbit.indexOf("<svg"), orbit.indexOf("</svg>") + 6),
};

const colors = HighlightStyle.define([
  { tag: [tags.tagName, tags.angleBracket], color: "var(--tag)" },
  { tag: [tags.attributeName, tags.propertyName], color: "var(--property)" },
  { tag: [tags.string, tags.color, tags.attributeValue], color: "var(--string)" },
  { tag: [tags.number, tags.unit, tags.keyword, tags.className], color: "var(--purple)" },
  { tag: [tags.comment, tags.documentMeta], color: "var(--muted)" },
]);

export function createEditor(parent, source, name, onChange) {
  const view = new EditorView({
    doc: source,
    parent,
    extensions: [
      EditorView.lineWrapping, lineNumbers(), foldGutter(), history(), html(), syntaxHighlighting(colors),
      keymap.of([...defaultKeymap, ...historyKeymap]),
      EditorView.contentAttributes.of({ "aria-label": name, autocapitalize: "off", spellcheck: "false" }),
      EditorView.updateListener.of(update => {
        if (update.docChanged) onChange(update.state.doc.toString());
      }),
    ],
  });
  // Keep the poster's editable text in reach without scrolling past the artwork.
  if (source === orbit) {
    const folds = ["style", "svg"].map(tag => {
      const start = source.indexOf("<" + tag);
      return foldEffect.of({ from: source.indexOf(">", start) + 1, to: source.indexOf("</" + tag + ">") });
    });
    view.dispatch({ effects: folds });
  }
  return view;
}
