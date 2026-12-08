#!/usr/bin/env python3
"""Text comparison for the ordinary preview; receives its observation on stdin."""
import difflib
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys
import xml.etree.ElementTree as ET

HTML_SPACE = re.compile(r"[ \t\r\n\f]+")
NODE = r'(?P<%s>\w+)(?:\["(?P<%s>[^"<>]*)"\])?'
EDGE = re.compile(NODE % ("start", "start_text") + r'\s+--\s+"(?P<edge>[^"<>]*)"\s+-->\s+' +
                  NODE % ("end", "end_text"), re.ASCII)
XML_NS = "{http://commonmark.org/xml/1.0}"
FRONT = re.compile(r"\A---[ \t]*\r?\n(.*?)^---[ \t]*(?:\r?\n|$)", re.M | re.S)
TYPE = re.compile(r"""(?m)^type:[ \t]*(?:([A-Za-z][A-Za-z0-9_-]*)|'([^'\n]+)'|"([^"\n]+)")(?:[ \t]+#[^\n]*)?[ \t]*\r?$""")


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


def source_blocks(raw, cmark, chart_gaps):
    src = raw.decode("utf-8")
    header = FRONT.match(src)
    if not header or declared_mode(header) != "Plain":
        raise Unsupported("expected one explicit type: Plain declaration")
    offset = header[0].count("\n")
    body = src[header.end():]
    body_lines = body.splitlines()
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
                opener = body_lines[line - offset - 1]
                if not re.match(r"^ {0,3}(?:`{3,}|~{3,})", opener):
                    raise Unsupported("indented code blocks are not qualified")
                if info and not re.fullmatch(r"[\w.+-]+(?: sketch)?", info):
                    raise Unsupported("unsupported fence info")
                code = (node.text or "").removesuffix("\n")
                if info == "mermaid":
                    try:
                        yield flowchart(code, line)
                    except Unsupported as gap:
                        chart_gaps.append(str(gap))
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


def matching_blocks(old, new):
    """Pair compatible blocks in order, preferring nearby text over kind alone."""
    a, b = len(old), len(new)
    if a == b and all(x["kind"] == y["kind"] for x, y in zip(old, new)):
        return list(zip(range(a), range(b)))

    def words(block):
        v = key(block)
        return v[1] + v[2] if v[0] == "flowchart" else tuple(v[1].split())

    x, y = list(map(words, old)), list(map(words, new))
    score = [[(0, 0.0)] * (b + 1) for _ in range(a + 1)]
    chosen = {}
    for i in reversed(range(a)):
        for j in reversed(range(b)):
            options = [(score[i + 1][j], i + 1, j), (score[i][j + 1], i, j + 1)]
            if old[i]["kind"] == new[j]["kind"]:
                count, similarity = score[i + 1][j + 1]
                weight = difflib.SequenceMatcher(None, x[i], y[j], autojunk=False).ratio()
                options.insert(0, ((count + 1, similarity + weight), i + 1, j + 1))
            score[i][j], ni, nj = max(options, key=lambda step: step[0])
            chosen[i, j] = ni, nj
    pairs = []
    i = j = 0
    while i < a and j < b:
        ni, nj = chosen[i, j]
        if ni > i and nj > j:
            pairs.append((i, j))
        i, j = ni, nj
    return pairs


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
        # Keep deletions distinct from surrounding edited paragraphs, even
        # when none of those paragraphs are exact anchors anymore.
        a, c = i, k
        for u, v in matching_blocks(expected[i:j], actual[k:l]) + [(j - i, l - k)]:
            b, d = i + u, k + v
            if a < b or c < d:
                edit = "replace" if a < b and c < d else "delete" if a < b else "insert"
                blocks(edit, a, b, c, d)
            if b < j and d < l:
                pair(expected[b], actual[d], d + 1)
            a, c = b + 1, d + 1
    return changes


def digest(data):
    return hashlib.sha256(data).hexdigest()


def coverage(capture, status, reason):
    reasons = filter(None, (reason, capture.get("capture_problem"), capture.get("chart_mount_problem")))
    return {"viewport": capture["viewport"], "theme": capture["theme"], "status": status,
            "compared": [], "excluded": list(dict.fromkeys(reasons)), "differences": []}


def report_text(request):
    captures = request["captures"]
    path = request.get("source")
    expected_sha = request.get("expected_source_sha256")
    result = {"source": path, "expected_source_sha256": expected_sha,
              "source_sha256": None, "html_sha256": request["html_sha256"],
              "source_mode": None, "captures": []}

    def refused(status, reason):
        result.update(status=status, reason=reason,
                      captures=[coverage(capture, status, reason) for capture in captures])
        return result

    if not path:
        return refused("unavailable", "no authored source was supplied")
    source = Path(path)
    directory = source.is_dir()
    if directory:
        result["source_mode"] = "directory"
        if not (source / "manifest.datom").is_file():
            return refused("unavailable", "source directory has no manifest.datom")
        result["source_mode"] = "Book directory"
    result["source_hash_kind"] = "sha256/NAR" if directory else "sha256/bytes"
    if not expected_sha or not re.fullmatch(r"[0-9a-f]{64}", expected_sha):
        return refused("unavailable", "no valid expected source SHA-256 was supplied")
    try:
        if directory:
            actual_sha = subprocess.run(["nix", "hash", "path", "--offline", "--type", "sha256",
                                         "--base16", str(source)], check=True, text=True,
                                        stdout=subprocess.PIPE, stderr=subprocess.PIPE).stdout.strip()
        else:
            raw = source.read_bytes()
            actual_sha = digest(raw)
    except (OSError, subprocess.SubprocessError):
        return refused("unavailable", "authored source is unreadable")
    result["source_sha256"] = actual_sha
    if actual_sha != expected_sha:
        return refused("unavailable", "authored source SHA-256 mismatch")
    if directory:
        return refused("unsupported", "Change directory and pinned baseline text are not qualified")

    chart_gaps = []
    try:
        result["source_mode"] = declared_mode(FRONT.match(raw.decode("utf-8")))
        if result["source_mode"] != "Plain":
            return refused("unsupported", f'{result["source_mode"]} source mode is not qualified')
        if not request.get("cmark"):
            return refused("unavailable", "no source parser in preview configuration")
        expected = source_blocks(raw, request["cmark"], chart_gaps)
    except (UnicodeDecodeError, Unsupported) as reason:
        return refused("unsupported", str(reason))
    except (OSError, subprocess.SubprocessError, ET.ParseError):
        return refused("unavailable", "independent source parser did not complete")

    for capture in captures:
        if capture.get("capture_problem"):
            result["captures"].append(coverage(capture, "unavailable", "the configured view did not capture"))
            continue
        observation = capture.get("page_text")
        if not observation or observation.get("error"):
            reason = (observation or {}).get("error", "preview has no rendered text observation")
            result["captures"].append(coverage(capture, "unavailable", reason))
            continue
        if observation["unsupported"]:
            row = coverage(capture, "unsupported", observation["unsupported"][0])
            row["excluded"] = observation["unsupported"]
            result["captures"].append(row)
            continue
        actual = actual_blocks(observation)
        gaps = chart_gaps + observation["unsupported_charts"]
        if capture.get("chart_mount_problem"):
            gaps = [capture["chart_mount_problem"], *gaps]
        a, b = expected, actual
        if gaps:
            # Do not call absent chart labels deletions. Prose/code elsewhere in
            # the view is still comparable; there is no whole-page parity.
            a, b = [[block for block in side if block["kind"] != "flowchart"] for side in (a, b)]
        compared = sorted({block["kind"] for block in a + b})
        differences = compare(a, b)
        status = (("partial" if compared else "unsupported") if gaps else
                  ("different" if differences else "equal"))
        row = {"viewport": capture["viewport"], "theme": capture["theme"], "status": status,
               "compared": compared, "excluded": list(dict.fromkeys(gaps)), "differences": differences}
        result["captures"].append(row)

    statuses = {row["status"] for row in result["captures"]}
    if not statuses:
        return refused("unavailable", "no captured views")
    if statuses <= {"equal", "different"}:
        result["status"] = "different" if "different" in statuses else "equal"
    elif len(statuses) == 1:
        result["status"] = next(iter(statuses))
    else:
        result["status"] = "partial"
    return result


def declared_mode(header):
    if not header:
        return "undeclared"
    if len(re.findall(r"(?m)^type:", header[1])) != 1:
        return "undeclared or ambiguous"
    match = TYPE.search(header[1])
    return next(value for value in match.groups() if value is not None) if match else "invalid declaration"


if __name__ == "__main__":
    print(json.dumps(report_text(json.load(sys.stdin)), ensure_ascii=False))
