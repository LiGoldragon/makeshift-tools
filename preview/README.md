# Optional text comparison in tall preview

Run this companion with the authored `type: Plain` Markdown, the exact HTML and
its SHA-256, the pinned tall-preview kit, and a new output directory:

```sh
preview/book-preview-text.py --preview-dir "$TALL_PREVIEW" --cmark "$CMARK_GFM" \
  "$SOURCE" "$HTML" "$SHA256" "$NEW_OUTPUT" local-mermaid-preview
```

`CMARK_GFM` names the cmark-gfm executable from the carrier's pinned nixpkgs
input. Use `unchanged` for the preview's no-Mermaid mode. The companion copies
the kit to scratch; the existing preview verifies the artifact hash, mounts
charts if requested, and takes its usual captures. The observation runs in the
same page and view just before capture. Neither the source nor the supplied
HTML, preview kit, or old receipts is modified. This is not a publishing check.

`text-differences.json` binds the source and HTML hashes and lists all
insertions, removals and replacements per viewport/theme. Source lines and
rendered block/character spans locate changes. An independent CommonMark/GFM
parse on one side and Chromium's rendered text on the other keep a renderer's
text loss from defining the expectation. Formatting syntax, URLs behind link
labels, list bullets and front matter are not reader text; struck text is.
Only collapsible HTML whitespace is folded in prose and labels. Literal
fenced-code text keeps its spacing; line endings follow the parsed document.
No punctuation, case or Unicode characters are folded. Nontext chrome,
including an empty Mermaid tooltip, is not part of this comparison.

This first grade supports unadorned Plain front matter; headings, paragraphs,
flat lists and tables; labelled literal fences; and the incident's flowchart
dialect (single quoted-label edges and optional quoted-label nodes). Flowchart
nodes are matched by ID, edge labels in drawing order, not by chart coordinates.
Other page modes, unsupported Markdown structures, and unsupported or
unmounted chart formats report `unsupported`, never parity from partial text.
The companion reports differences or unsupported coverage without preventing
preview or publishing.
