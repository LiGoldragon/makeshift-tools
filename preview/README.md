# Ordinary tall preview

Use the preview entrypoint with the checked HTML and exact authored source:

```sh
preview "$HTML" "$HTML_SHA256" "$NEW_OUTPUT" local-mermaid-preview "$SOURCE" "$SOURCE_SHA256"
```

The first four arguments are unchanged. Use `unchanged` to leave the exact
HTML unmounted. A legacy call without source identity still produces its
screenshots; text comparison is **unavailable**, never equal. The source
SHA-256 is the bytes of a file, or the hex SHA-256 of a directory's NAR
(`nix hash path --offline --type sha256 --base16 "$SOURCE"`). Pass both
digests from the chosen source/artifact pair, not from text recovered from the
HTML. A source mismatch does not stop the preview. The existing HTML hash
check still refuses a mismatched artifact.

The usual `receipt.json` path is printed. Its `text_comparison` field points to
`text-differences.json` and gives the coverage status and source identity.
Every captured view reports which text channels were checked, what was
excluded, and all insertions, removals and replacements in the compared
channels. The input HTML is unchanged; local Mermaid preview mounts only in
the preview browser. Preview and its comparison are not a publishing check.

## Coverage

The expected text is parsed independently from explicit Plain Markdown, not
from the renderer's HTML. It includes headings, prose, flat list items,
table cells, literal fences (including unlabelled ones), and flowcharts in the quoted-label
dialect. Formatting syntax, link destinations, list markers and front matter
are not reader text; struck words are. Only collapsible HTML whitespace is
folded in prose and labels; fenced-code spacing, case, punctuation and
Unicode are retained. Flowchart nodes are matched by ID and edge labels by
their order, not by coordinates.

In `unchanged` on a charted page, the raw HTML still gets its normal captures.
Unrendered charts, and charts outside the qualified syntax, exclude the
chart text channel; any comparable prose/code is still checked. A capture
that cannot fit the existing limits remains unavailable, with its reason,
while other valid captures are kept. The result is partial, unsupported,
or unavailable, not parity. An unsupported non-chart construct
can prevent comparison of its view. NewModule, ModuleEdit, undeclared files
and Book directories (including Change) do not yet have qualified text
projection. Directory source identity can be verified without asserting
coverage of its pinned baseline and merged rendering.

## Runtime

Keep the tall kit's pinned Chromium, Mermaid bundle, presentation settings,
and capture limits in its `preview.json` (or set
`BOOK_PREVIEW_CONFIGURATION` to that configuration). Also set the `cmark`
field to the cmark-gfm executable from the pinned nixpkgs input. Use the
native entrypoint above, not a separate comparison command. It reuses one
browser navigation per view and lists the comparison alongside the usual
screenshots. `VERSION` is the preview kit version, independent of the Book
carrier; deployment of the kit is separate.
