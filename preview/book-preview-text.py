#!/usr/bin/env python3
"""Opt-in text comparison for the exact Plain dialect on a tall-preview capture."""
import argparse
import difflib
import hashlib
import json
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import xml.etree.ElementTree as ET

HTML_SPACE = re.compile(r"[ \t\r\n\f]+")
NODE = r'(?P<%s>\w+)(?:\["(?P<%s>[^"<>]*)"\])?'
EDGE = re.compile(NODE % ("start", "start_text") + r'\s+--\s+"(?P<edge>[^"<>]*)"\s+-->\s+' +
                  NODE % ("end", "end_text"), re.ASCII)
XML_NS = "{http://commonmark.org/xml/1.0}"


class Unsupported(ValueError):
    pass


def space(text):
    # Only characters collapsed in ordinary HTML flow. Keep NBSP, joiners, etc.
    return HTML_SPACE.sub(" ", text).strip(" ")


def kind(node):
    return node.tag.removeprefix(XML_NS)


def flowchart(source, line):
    lines = source.splitlines()
    if not lines or not re.fullmatch(r"flowchart (?:TB|TD|BT|LR|RL)", lines[0].strip()):
        raise Unsupported(f"line {line}: not a supported flowchart declaration")
    nodes = {}
    edges = []
    for n, row in enumerate(lines[1:], line + 2):
        if not row.strip():
            continue
        match = EDGE.fullmatch(row.strip())
        if not match:
            raise Unsupported(f"line {n}: flowchart syntax beyond quoted nodes and single quoted labelled edges")
        for side in ("start", "end"):
            node = match[side]
            label = match[side + "_text"]
            nodes.setdefault(node, (n, node))
            if label is not None:
                nodes[node] = (n, label)
        edges.append({"kind": "edge", "text": match["edge"], "line": n})
    return {"kind": "flowchart", "line": line,
            "nodes": [{"kind": f"node {node}", "text": text, "line": n}
                      for node, (n, text) in sorted(nodes.items())],
            "edges": edges}


def inline(node):
    tag = kind(node)
    if tag in {"text", "code"}:
        return node.text or ""
    if tag in {"softbreak", "linebreak"}:
        return " "
    if tag in {"heading", "paragraph", "emph", "strong", "strikethrough", "link", "table_cell"}:
        return "".join(map(inline, node))
    raise Unsupported(f"unsupported inline Markdown: {tag}")


def source_blocks(raw, cmark):
    src = raw.decode("utf-8")
    header = re.match(r"\A---[ \t]*\r?\ntype:[ \t]*Plain[ \t]*\r?\n---[ \t]*\r?\n", src)
    if not header:
        raise Unsupported("expected explicit, unadorned type: Plain front matter")
    offset = header[0].count("\n")
    body = src[header.end():]
    parsed = subprocess.run(
        [str(cmark), "--to", "xml", "--sourcepos", "--strikethrough-double-tilde",
         "--extension", "strikethrough", "--extension", "table"],
        input=body.encode("utf-8"), check=True, stdout=subprocess.PIPE,
    ).stdout
    root = ET.fromstring(parsed)

    def blocks(node, line=None):
        tag = kind(node)
        if pos := node.get("sourcepos"):
            line = int(pos.partition(":")[0]) + offset
        try:
            if tag in {"heading", "paragraph", "table_cell"}:
                label = {"heading": "h" + node.get("level", ""), "table_cell": "cell"}.get(tag, "p")
                yield {"kind": label, "line": line, "text": inline(node)}
            elif tag == "code_block":
                info = node.get("info", "")
                if not re.fullmatch(r"[\w.+-]+(?: sketch)?", info):
                    raise Unsupported("unlabelled/indented code or unsupported fence info")
                code = (node.text or "").removesuffix("\n")
                if info == "mermaid":
                    yield flowchart(code, line)
                else:
                    yield {"kind": "code", "line": line, "text": code}
            elif tag == "item":
                if len(node) != 1 or kind(node[0]) != "paragraph":
                    raise Unsupported("non-flat Markdown list")
                yield {"kind": "item", "line": line, "text": inline(node[0])}
            elif tag in {"document", "list", "table", "table_header", "table_row"}:
                for child in node:
                    yield from blocks(child, line)
            elif tag == "thematic_break" or (tag == "html_block" and
                    re.fullmatch(r"<!--[^\n]*-->[\r\n]*", node.text or "")):
                pass
            else:
                raise Unsupported(f"unsupported Markdown block: {tag}")
        except Unsupported as exc:
            if str(exc).startswith("line "):
                raise
            raise Unsupported(f"line {line}: {exc}") from exc

    return list(blocks(root))


def actual_blocks(observation):
    actual = []
    for block in observation["blocks"]:
        if block["kind"] == "flowchart":
            actual.append({"kind": "flowchart",
                           "nodes": [{"kind": f"node {node['id']}", "text": node["text"]}
                                     for node in sorted(block["nodes"], key=lambda x: x["id"])],
                           "edges": [{"kind": "edge", "text": text} for text in block["edges"]]})
        else:
            actual.append(block)
    return actual


def key(block):
    tag = block["kind"]
    if tag == "flowchart":
        return tag, tuple(map(key, block["nodes"])), tuple(map(key, block["edges"]))
    text = block["text"]
    return tag, text if tag == "code" else space(text)


def compare(expected, actual):
    """List all ordered replace/insert/delete hunks, with finer spans in changed blocks."""
    keys = list(map(key, expected)), list(map(key, actual))
    changes = []

    def blocks(edit, i, j, k, l):
        changes.append({"edit": edit, "expected_blocks": expected[i:j], "actual_blocks": actual[k:l],
                        "source_line_near": expected[min(i, len(expected)-1)]["line"] if expected else None,
                        "rendered_blocks": [k + 1, l + 1]})

    def pair(a, b, ai):
        if a["kind"] == "flowchart":
            for channel in ("nodes", "edges"):
                changes.extend({"chart_source_line": a["line"], "channel": channel, **entry}
                               for entry in compare(a[channel], b[channel]))
        else:
            x, y = key(a)[1], key(b)[1]
            for edit, start, stop, at, end in difflib.SequenceMatcher(None, x, y, autojunk=False).get_opcodes():
                if edit != "equal":
                    changes.append({"edit": edit, "kind": a["kind"], "source_line": a["line"],
                                    "rendered_block": ai, "expected_span": [start, stop],
                                    "actual_span": [at, end], "expected": x[start:stop], "actual": y[at:end]})

    for op, i, j, k, l in difflib.SequenceMatcher(None, *keys, autojunk=False).get_opcodes():
        if op == "equal":
            continue
        if op != "replace":
            blocks(op, i, j, k, l)
            continue
        # Recover corresponding block types inside a changed run. In particular,
        # a changed paragraph beside a deleted one gets two separate findings.
        old = [b["kind"] for b in expected[i:j]]
        new = [b["kind"] for b in actual[k:l]]
        for edit, a, b, c, d in difflib.SequenceMatcher(None, old, new, autojunk=False).get_opcodes():
            if edit == "equal":
                for ix, jx in zip(range(i + a, i + b), range(k + c, k + d)):
                    pair(expected[ix], actual[jx], jx + 1)
            else:
                blocks(edit, i + a, i + b, k + c, k + d)
    return changes


def digest(data):
    return hashlib.sha256(data).hexdigest()


def observe(preview_dir, html, sha, output, mode):
    # Run the exact existing preview with one read-only observation after it mounts.
    # Never edit the supplied preview kit, HTML, or its past receipts.
    with tempfile.TemporaryDirectory(prefix="preview-text-") as scratch:
        scratch = Path(scratch)
        for name in ("preview", "preview.clj", "preview.json", "cdp.clj", "capture-errors.js"):
            shutil.copy2(preview_dir / name, scratch / name)
        origin = (preview_dir / "inspect.js").read_text(encoding="utf-8")
        observer = Path(__file__).with_name("page-text.js").read_text(encoding="utf-8")
        (scratch / "inspect.js").write_text(
            f"(async (...args) => ({{...await ({origin})(...args), page_text: ({observer})()}}))",
            encoding="utf-8",
        )
        subprocess.run([scratch / "preview", html, sha, output, mode], check=True)
    return json.loads((output / "receipt.json").read_text(encoding="utf-8"))


def run(args):
    raw = args.source.read_bytes()
    receipt = observe(args.preview_dir, args.html, args.sha256, args.output, args.mode)
    report = {"source_sha256": digest(raw), "html_sha256": args.sha256, "captures": []}
    if receipt["html_sha256"] != args.sha256 or args.source.read_bytes() != raw:
        raise ValueError("preview HTML identity mismatch or source changed during the preview")
    try:
        expected = source_blocks(raw, args.cmark)
    except Unsupported as reason:
        report.update(status="unsupported", reason=str(reason))
    else:
        for capture in receipt["captures"]:
            observation = capture["page_text"]
            row = {"viewport": capture["viewport"], "theme": capture["theme"]}
            if observation["unsupported"]:
                row.update(status="unsupported", reasons=observation["unsupported"])
            else:
                differences = compare(expected, actual_blocks(observation))
                row.update(status="different" if differences else "equal", differences=differences)
            report["captures"].append(row)
        statuses = {row["status"] for row in report["captures"]}
        report["status"] = ("unsupported" if not statuses or "unsupported" in statuses else
                            "different" if "different" in statuses else "equal")
    result = args.output / "text-differences.json"
    result.write_text(json.dumps(report, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    print(f"{report['status']}: {result}")


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--preview-dir", type=Path, required=True, help="exact tall-preview kit")
    ap.add_argument("--cmark", type=Path, required=True, help="pinned cmark-gfm executable")
    ap.add_argument("source", type=Path)
    ap.add_argument("html", type=Path)
    ap.add_argument("sha256")
    ap.add_argument("output", type=Path)
    ap.add_argument("mode", choices=["unchanged", "local-mermaid-preview"])
    run(ap.parse_args())


if __name__ == "__main__":
    main()
