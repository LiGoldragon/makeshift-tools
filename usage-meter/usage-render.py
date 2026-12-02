"""Draw a standalone, offline dashboard from a versioned usage snapshot."""
from __future__ import annotations

import math
import re
import sys
from html import escape
from zoneinfo import ZoneInfo, ZoneInfoNotFoundError

from meter import (
    FULL_QUOTA, REPORT_SCHEMA, SECONDS_PER_MINUTE, cli, configured_path, json_object,
    load_configuration, nonnegative_integer, number, observation_instant, percent, utc,
)


def css_tokens(tokens, pattern):
    for name, value in tokens.items():
        if not re.fullmatch(r"[a-z][a-z0-9-]*", name) or not re.fullmatch(pattern, value):
            raise ValueError("invalid dashboard theme token")
    return ";".join(f"--{name}:{value}" for name, value in tokens.items())


def stylesheet(path):
    text = path.read_text(encoding="utf-8")
    if (re.search(r"[<\\@]", text) or "/*" in text
            or re.search(r"\b(?:url|image-set|src)\s*\(", text, re.I)):
        raise ValueError("dashboard stylesheet cannot load external resources or contain markup")
    return text


def coordinate(value):
    return f"{value:.6f}".rstrip("0").rstrip(".") or "0"


def point(x, y):
    return f"{coordinate(x)} {coordinate(y)}"


def glyph(name, label=None):
    attributes = f' role="img" aria-label="{escape(label)}"' if label else ' aria-hidden="true"'
    return f'<i class="glyph glyph-{name}"{attributes}></i>'


class Geometry:
    def __init__(self, fields):
        def lengths(*names):
            values = [number(fields[key]) for key in names]
            if any(value is None or value <= 0 for value in values):
                raise ValueError("invalid dashboard geometry")
            return values

        self.width, self.height, self.center_y, self.radius, self.sweep, self.marker_inner, self.marker_outer, self.value_offset, self.label_offset = lengths(
            "dial-width", "dial-height", "dial-center-y", "dial-radius", "dial-degrees",
            "dial-marker-inner", "dial-marker-outer", "dial-value-offset", "dial-label-offset",
        )
        self.timeline_width, self.timeline_height, self.inset = lengths(
            "timeline-width", "timeline-height", "timeline-inset",
        )
        if (self.sweep <= 180 or self.sweep >= 360 or self.inset * 2 >= self.timeline_width
                or self.marker_inner >= self.marker_outer or self.center_y >= self.height
                or self.marker_outer >= min(self.center_y, self.width / 2)):
            raise ValueError("invalid dashboard geometry")

    def arc_point(self, share, radius):
        angle = math.radians(270 - self.sweep / 2 + self.sweep * share / FULL_QUOTA)
        return point(self.width / 2 + math.cos(angle) * radius,
                     self.center_y + math.sin(angle) * radius)

    def dial(self, actual, expected, value_label, spent_label, accessibility):
        start, end = (self.arc_point(mark, self.radius) for mark in (0, FULL_QUOTA))
        radius = coordinate(self.radius)
        arc = f"M {start} A {radius} {radius} 0 1 1 {end}"
        parts = [f'<path class="dial-track" d="{arc}"/>']
        if actual is not None and actual > 0:
            parts.append(f'<path class="dial-fill" d="{arc}" pathLength="{FULL_QUOTA}"'
                         f' stroke-dasharray="{coordinate(actual)} {FULL_QUOTA}"/>')
        if expected is not None:
            inner, outer = (self.arc_point(expected, mark) for mark in (self.marker_inner, self.marker_outer))
            parts.append(f'<path class="dial-marker" d="M {inner} L {outer}"/>')
        x = coordinate(self.width / 2)
        center = coordinate(self.center_y + self.value_offset)
        caption = coordinate(self.center_y + self.label_offset)
        tone = " absent" if actual is None else ""
        parts.extend((
            f'<text class="dial-number{tone}" x="{x}" y="{center}">{escape(value_label)}</text>',
            f'<text class="dial-label" x="{x}" y="{caption}">{escape(spent_label)}</text>',
        ))
        return (f'<svg class="dial" viewBox="0 0 {point(self.width, self.height)}"'
                f' role="img" aria-label="{escape(accessibility)}">{"".join(parts)}</svg>')

    def timeline_x(self, phase):
        return self.inset + phase * (self.timeline_width - 2 * self.inset)

    def timeline(self, elapsed, interval_count, accessibility):
        y = self.timeline_height / 2
        span = self.timeline_width - 2 * self.inset
        left, right = point(self.inset, y), point(self.timeline_width - self.inset, y)
        parts = [f'<path class="timeline-track" d="M {left} L {right}"/>']
        if elapsed is not None:
            x = self.timeline_x(elapsed)
            if elapsed > 0:
                parts.append(f'<path class="timeline-fill" d="M {left} L {point(x, y)}"/>')
        for mark in range(interval_count + 1):
            tick = self.inset + span * mark / interval_count
            parts.append(f'<circle class="timeline-tick" cx="{coordinate(tick)}" cy="{coordinate(y)}"/>')
        if elapsed is not None:
            parts.append(f'<circle class="timeline-now" cx="{coordinate(x)}" cy="{coordinate(y)}"/>')
        return (f'<svg class="timeline" viewBox="0 0 {point(self.timeline_width, self.timeline_height)}"'
                f' role="img" aria-label="{escape(accessibility)}">{"".join(parts)}</svg>')


class Presentation:
    def __init__(self, fields, config_directory):
        self.fields = fields
        self.text = fields["text"]
        self.zone = ZoneInfo(fields["time_zone"])
        self.decimals = fields["decimal_places"]
        if type(self.decimals) is not int or not 0 <= self.decimals <= 6:
            raise ValueError("invalid dashboard display precision")
        self.geometry = Geometry(fields["geometry"])
        self.style = stylesheet(configured_path(config_directory, fields["stylesheet"]))
        hex_color = r"#[0-9a-fA-F]{6}(?:[0-9a-fA-F]{2})?"
        colors = fields["colors"].copy()
        self.canvas = css_tokens({"usage-meter-canvas": colors.pop("canvas")}, hex_color)
        self.theme = css_tokens(colors, hex_color)
        self.palettes = {key: css_tokens(palette, hex_color) for key, palette in fields["palettes"].items()}
        self.ticks = fields["timeline_intervals"]
        if type(self.ticks) is not int or not 1 <= self.ticks <= 31:
            raise ValueError("invalid dashboard timeline interval count")

    def label(self, key):
        return escape(self.text[key])

    def date(self, timestamp, kind):
        if timestamp is None:
            return self.text["missing"]
        if observation_instant(timestamp) is None:
            raise ValueError("invalid report timestamp")
        return utc(timestamp).astimezone(self.zone).strftime(self.fields["formats"][kind])

    def decimal(self, value):
        formatted = f"{value:.{self.decimals}f}"
        return formatted.rstrip("0").rstrip(".") if self.decimals else formatted

    def quota(self, value):
        return self.text["missing"] if value is None else self.text["percent"].format(value=self.decimal(value))

    def duration(self, seconds):
        if seconds is None:
            return self.text["missing"]
        if number(seconds) is None or seconds < 0:
            raise ValueError("invalid dashboard duration")
        total_minutes = int(seconds // SECONDS_PER_MINUTE)
        hours, minutes = divmod(total_minutes, 60)
        days, hours = divmod(hours, 24)
        if days:
            return self.text["days_hours"].format(days=days, hours=hours)
        if hours:
            return self.text["hours_minutes"].format(hours=hours, minutes=minutes)
        if minutes:
            return self.text["minutes"].format(minutes=minutes)
        return self.text["seconds"].format(seconds=int(seconds))

    def observation_age(self, seconds):
        if (seconds is not None and number(seconds) is not None
                and SECONDS_PER_MINUTE <= seconds < SECONDS_PER_MINUTE ** 2):
            minutes, remainder = divmod(int(seconds), SECONDS_PER_MINUTE)
            return self.text["minutes_seconds"].format(minutes=minutes, seconds=remainder)
        return self.duration(seconds)

    def measure(self, label, value, unit=None, tone=None):
        known = value is not None
        classes = "measure" if known else "measure absent"
        if known and tone:
            classes += " " + tone
        title = f' aria-label="{self.label("unknown")}"' if not known else ""
        suffix = f'<span class="unit">{escape(unit)}</span>' if unit and known else ""
        mark = "" if known else self.text["missing"]
        return (f'<div class="{classes}"{title}><span class="stat-label">{escape(label)}</span>'
                f'<strong>{escape(value if known else mark)}{suffix}</strong></div>')

    def timeline(self, window, report_time):
        active = window is not None and window["state"] in ("active", "usage_unknown")
        reset = window["resets_at"] if active else None
        duration = window["duration_minutes"] if active else None
        elapsed = start = None
        if reset is not None:
            if observation_instant(reset) is None or not nonnegative_integer(duration):
                raise ValueError("invalid dashboard window")
            start = reset - duration * SECONDS_PER_MINUTE
            if not start <= report_time < reset:
                raise ValueError("dashboard window does not contain report time")
            elapsed = (report_time - start) / (reset - start)
        start_date = self.date(start, "axis")
        reset_date = self.date(reset, "axis")
        description = self.text["timeline_description"].format(
            start=start_date, end=reset_date, now=self.date(report_time, "stamp"))
        axis = self.geometry.timeline(elapsed, self.ticks, description)
        flag = ""
        if elapsed is not None:
            position = coordinate(FULL_QUOTA * self.geometry.timeline_x(elapsed) / self.geometry.timeline_width)
            flag = f'<span class="now-label" style="--now-position:{position}%">{self.label("now")}</span>'

        def endpoint(name, timestamp, date):
            hour = self.date(timestamp, "axis_time") if timestamp is not None else ""
            details = f'<span class="axis-time">{escape(hour)}</span>' if hour else ""
            return (f'<div><span class="stat-label">{self.label(name)}</span>'
                    f'<span class="axis-date">{escape(date)}{details}</span></div>')
        return (f'<div class="window"><span class="eyebrow">{self.label("week")}</span>'
                f'<div class="timeline-stage">{flag}{axis}</div>'
                f'<div class="axis">{endpoint("start", start, start_date)}{endpoint("reset", reset, reset_date)}</div>'
                '</div>'), elapsed

    def credit_list(self, credits, current):
        count = credits["available_count_as_observed"] if current else None
        if count is not None and nonnegative_integer(count) is None:
            raise ValueError("invalid dashboard reset-credit count")
        value = self.text["missing"] if count is None else str(count)
        tokens = []
        if current:
            for credit in credits["available_as_observed"]:
                expiry = credit["expiry"]
                if expiry not in ("dated", "no_expiry", "unknown"):
                    raise ValueError("invalid dashboard reset-credit expiry")
                date = (self.date(credit["expires_at"], "expiry") if expiry == "dated" else
                        self.text["no_expiry"] if expiry == "no_expiry" else self.text["missing"])
                state = credit["deadline_state"]
                tone = " warning" if state in ("near", "passed") else ""
                label = self.text["expired"] if state == "passed" else self.text["expires"]
                description = f'{label} {date}' if expiry == "dated" else (
                    self.text["unknown"] if expiry == "unknown" else self.text["no_expiry"])
                tokens.append(f'<li class="credit-chip{tone}" aria-label="{escape(description)}">'
                              f'{glyph("expiry")}{escape(date)}</li>')
        known = count is not None
        marks = (f'<div class="expiries"><span class="stat-label">{self.label("expires")}</span>'
                 f'<ul class="credit-list" aria-label="{self.label("expires")}">{"".join(tokens)}</ul></div>'
                 if tokens else "")
        coverage = credits["coverage"]
        status = (f'<span class="coverage" aria-label="{self.label("partial")}">~</span>'
                  if current and coverage in ("partial", "unverified", "inconsistent") else "")
        return (f'<div class="credits"><div class="credit-heading"><span class="eyebrow">{self.label("credits")}</span>'
                f'<strong class="count{"" if known else " absent"}">{escape(value)}</strong>{status}</div>{marks}</div>')

    def subscription(self, row, report_time):
        view = {entry["key"]: entry for entry in row["windows"]}
        key = self.fields["primary_window"]
        current = row["state"] == "current"
        window = view.get(key) if current else None
        axis, elapsed = self.timeline(window, report_time)
        active = window is not None and window["state"] == "active"
        raw = window["spent_pct_as_observed"] if active else None
        if raw is not None and percent(raw) is None:
            raise ValueError("invalid dashboard usage percentage")
        even_evidence = window["even_pace_as_observed"] if window else None
        if even_evidence is not None and percent(even_evidence["expected_pct"]) is None:
            raise ValueError("invalid dashboard pace percentage")
        pace = elapsed * FULL_QUOTA if elapsed is not None and even_evidence is not None else None
        actual_label, expected_label = self.quota(raw), self.quota(pace)
        gap = ""
        if raw is not None and pace is not None:
            delta = raw - pace
            magnitude = self.decimal(abs(delta))
            direction = "level" if float(magnitude) == 0 else "ahead" if delta > 0 else "behind"
            gap = f'<span class="pace-gap">{escape(self.text[direction].format(value=magnitude))}</span>'
        gauge = self.geometry.dial(
            raw, pace, actual_label, self.text["used"],
            self.text["dial_description"].format(actual=actual_label, expected=expected_label),
        )
        age = self.observation_age(row.get("observation_age_seconds"))
        freshness_class = "" if current else " absent"
        provider = escape(row["label"])
        palette = self.palettes.get(row["key"], self.palettes["default"])
        time_left = window["seconds_until_reset"] if window else None
        rate = window["points_per_day_to_reset"] if active else None
        if rate is not None and (number(rate) is None or rate < 0):
            raise ValueError("invalid dashboard spending rate")
        metrics = (
            self.measure(self.text["time_left"], self.duration(time_left) if time_left is not None else None,
                         tone="warning" if window and window["reset_near"] else None)
            + self.measure(self.text["daily_rate"], self.quota(rate) if rate is not None else None,
                           self.text["daily_unit"])
        )
        scoped = []
        for field, entry in view.items():
            if field == key:
                continue
            spent = entry["spent_pct_as_observed"] if current and entry["state"] == "active" else None
            if spent is not None and percent(spent) is None:
                raise ValueError("invalid dashboard scope percentage")
            label = self.fields["scope_labels"].get(field, entry["label"])
            scoped.append(
                f'<span class="scope{"" if spent is not None else " absent"}">{escape(label)}'
                f' <strong>{escape(self.quota(spent))}</strong></span>'
            )
        scoped_marks = f'<div class="scopes">{"".join(scoped)}</div>' if scoped else ""
        availability = ""
        if current and row["ordinary_usage_allowed_as_observed"] is False:
            availability = f'<span class="availability warning">{self.label("blocked")}</span>'
        credits = self.credit_list(row["reset_credits"], current and row["reset_credits"]["current"])
        return (
            f'<article class="subscription" style="{escape(palette)}"><header class="panel-head">'
            f'<div class="name">{glyph("provider")}<h2>{provider}</h2></div>'
            f'<div class="observation{freshness_class}" title="{self.label("snapshot_age_hint")}">'
            f'{self.label("age")} <strong>{escape(age)}</strong></div>{availability}</header>'
            f'<div class="comparison">{gauge}<div class="pace">'
            f'<span class="eyebrow">{glyph("reference")}{self.label("even_pace")}</span>'
            f'<strong class="pace-number{"" if pace is not None else " absent"}">{escape(expected_label)}</strong>'
            f'{gap}</div></div>{axis}<div class="metrics">{metrics}</div>'
            f'<footer class="panel-foot">{credits}{scoped_marks}</footer></article>'
        )

    def render(self, report):
        if report["schema"] != REPORT_SCHEMA or not isinstance(report["subscriptions"], list):
            raise ValueError("unsupported usage meter report")
        stamp = report["report_at"]
        if observation_instant(stamp) is None:
            raise ValueError("invalid dashboard report timestamp")
        panels = "".join(self.subscription(row, stamp) for row in report["subscriptions"])
        title = self.label("title")
        policy = ("default-src 'none'; style-src 'unsafe-inline'; base-uri 'none'; "
                  "form-action 'none'; frame-src 'none'")
        return (
            '<!doctype html>\n<html lang="' + self.label("language") + '"><head><meta charset="utf-8">'
            '<meta name="viewport" content="width=device-width,initial-scale=1">'
            f'<meta http-equiv="Content-Security-Policy" content="{policy}">'
            f'<title>{title}</title><style>html:has(> body > .usage-meter-surface),'
            f'.usage-meter-surface{{{self.canvas}}}\n.usage-meter-surface{{{self.theme}}}\n{self.style}</style></head>'
            '<body><div class="usage-meter-surface"><main class="dashboard"><header class="masthead">'
            f'<div><div class="mast-kicker">{glyph("mast")}{self.label("kicker")}</div><h1>{title}</h1></div>'
            f'<div class="stamp"><span class="stat-label">{self.label("as_of")}</span>'
            f'<strong>{escape(self.date(stamp, "stamp"))}</strong></div>'
            f'</header><div class="panels">{panels}</div></main></div></body></html>'
        )


def main():
    parser, arguments = cli()
    try:
        path = arguments.config.resolve()
        config = load_configuration(path)
        dashboard = Presentation(config["presentation"], path.parent)
        result = dashboard.render(json_object(sys.stdin.buffer.read()))
        print(result)
    except (OSError, KeyError, ValueError, TypeError, AttributeError, ZoneInfoNotFoundError) as error:
        parser.error(type(error).__name__)


if __name__ == "__main__":
    main()
