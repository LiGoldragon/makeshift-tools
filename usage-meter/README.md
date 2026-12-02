# Weekly usage meter 0.1.3

Two Python 3.10+ commands, no install, service, or polling. Run them from this directory:

```sh
python3 -B usage-read.py --config usage-meter.example.json > observed.json
python3 -B usage-render.py --config usage-meter.example.json < observed.json > charts.html
```

The output stays local. Use a private location: even sanitized usage can be
private. Open the complete HTML document directly in a browser; it draws
charts with inline SVG and CSS. It has no scripts, external fonts or assets,
and makes no network requests. It can render a saved snapshot without running
the reader again.

## Configuration and sources

Copy the example to choose the subscription roster, labels, trusted read-only
commands, deadlines, thresholds, snapshot freshness, local time zone, and text.
Reader source paths and the command working directory are relative to the
configuration file (unless absolute); file sources also accept home-relative
paths beginning with `~`. The example expects the existing
`../codex-usage` and a plain Codex executable on PATH. If `codex` there is a
remote-control wrapper, configure the plain executable as the argument to
`--codex`. Do not use a redemption helper, an arbitrary downloaded shim, or an
untrusted configuration.

- **Codex:** uses the existing `codex-usage --json` helper, which requests
  `account/rateLimits/read`. It selects the configured bucket and identifies
  the weekly window by duration, whether in primary or secondary. The provider's
  included-usage allowance flag, weekly utilization, and reset-credit metadata
  are separate facts. Helper stderr and raw response are never output or saved.
- **Claude:** reads only the already-written local status-line projection
  configured as `~/.cache/claude-rate-limits.json`. It reads `at`,
  `rate_limits.seven_day.used_percentage` (0–100), and
  `rate_limits.seven_day.resets_at`. Timestamps are Unix seconds; the callback
  time can be fractional. Use only the projection from the known local producer:
  it has no account identity. The
  timestamp and age describe the local callback, not Anthropic's measurement.
  Missing, invalid, future-dated or stale snapshots, and snapshots from a window
  that already reset, do not yield a current weekly amount or scheduled reset.
  The sample accepts ages through 30 minutes. Scoped caps, included-use
  permission, and held resets remain unknown from this feed. The tool never
  invokes Claude, a callback, Energy, or an authenticated Claude provider request.
- **Optional imported evidence:** instead of the local status-line source, an
  authorized operator can choose `sanitized_snapshot` and provide a timestamped,
  scrubbed observation from Claude's
  [Settings → Usage](https://support.claude.com/en/articles/11647753-how-do-usage-and-length-limits-work),
  which [also shows limit reset expiries](https://support.claude.com/en/articles/17007452-what-is-a-limit-reset).
  Give scope labels only when evidenced and omit unknown credits or allowance.
- An installed client does not prove a separate subscription. Do not combine
  accounts or add scoped caps to a shared weekly window.

Example Claude observation (synthetic timestamps; Unix seconds, percentage of the
named window). Set Claude's `source` to
`{"kind":"sanitized_snapshot","subscription":"claude","path":"claude-observation.json"}`
to read it. A credit entry has
`expires_at` (or `"expiry": "no_expiry"` if explicitly non-expiring); no credit
identifiers or account details belong in the observation.

```json
{
  "schema": "usage-observation/v1",
  "subscription": "claude",
  "observed_at": 1796000000,
  "windows": {
    "week": {"spent_pct": 28.5, "resets_at": 1796300000},
    "fable-week": {"spent_pct": 11, "resets_at": 1796300000}
  },
  "credits": {"available_count": 1, "available": [{"expires_at": 1796400000}]}
}
```

## Dashboard appearance

The configuration's `presentation` section names a local stylesheet and supplies
colours, per-subscription accents, the chart's geometry and its short labels.
The stylesheet controls layout, type, and size. Copy it beside a local config
or set its path explicitly. The renderer embeds it without fetching anything;
external CSS resources and markup are not accepted. The shipped skin scopes
its palette, typography, and styles to the dashboard surface; the document can
also be embedded in a host page. When mounted directly inside the host body,
its outer HTML/body spacing is reset and the viewport gutter matches the
dashboard canvas.

The gauge compares the last observed spend with even pace at the report time.
The timeline scales from the weekly start to reset, with “now” frozen as of the
snapshot, not the moment the file is opened. Percent per day is a share of the
whole weekly quota. A dash denotes unknown; an observed zero is shown as zero.

## What a reading means

The versioned JSON handoff `usage-meter/v1` contains an array of subscriptions
and a report timestamp. A null field means unknown or inapplicable; state and
finding explain why. Credit counts and expiries are as observed, can be incomplete,
and never include reset IDs. A failed or stale source does not stand in for a
current balance. The dashboard shows an observation and a pacing reference,
not usage history.

For each weekly window, the start is the reported reset minus the configured
duration. Even expected spend is the percentage of the window elapsed at the
observation, and signed delta is actual minus expected in percentage points.
The independent spend-by target (24 hours before reset in the example) reaches
100% earlier. Rates divide unused percentage points by 24-hour days left as
of the report; they are planning rates, not predictions or spending authority.
The target rate is unknown after the target passes; a blocked or stale
observation does not produce a rate. Dates are shown in the configured zone;
elapsed time uses real seconds rather than calendar-day boundaries.

Run fixtures without any provider access:

```sh
python3 -B -m unittest -v
```
