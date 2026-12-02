"""Render one usage snapshot as an HTML fragment for a Mermaid-owning page."""
from __future__ import annotations

import re
import sys
from html import escape
from zoneinfo import ZoneInfo, ZoneInfoNotFoundError

from meter import (
    FULL_QUOTA, REPORT_SCHEMA, SECONDS_PER_MINUTE, cli,
    json_object, load_configuration, nonnegative_integer, number, observation_instant, percent, utc,
)


class Presentation:
    def __init__(self, fields):
        self.text = fields["text"]
        self.zone = ZoneInfo(fields["time_zone"])
        self.time_format = fields["timestamp_format"]
        self.decimals = fields["decimal_places"]
        if type(self.decimals) is not int or not 0 <= self.decimals <= 15:
            raise ValueError("invalid decimal precision")
        self.chart_labels = tuple(self.text[key] for key in (
            "chart_start", "chart_observation", "chart_reset", "chart_quota",
        ))
        if (any(not re.fullmatch(r"[A-Za-z0-9 %()_-]+", label) for label in self.chart_labels)
                or len(set(self.chart_labels[:3])) != 3):
            raise ValueError("invalid or ambiguous Mermaid axis labels")

    def date(self, timestamp):
        if timestamp is None:
            return self.text["unknown"]
        if observation_instant(timestamp) is None:
            raise ValueError("invalid report timestamp")
        return utc(timestamp).astimezone(self.zone).strftime(self.time_format)

    def decimal(self, value, key):
        if value is None:
            return self.text["unknown"]
        value = number(value)
        if value is None:
            raise ValueError("invalid report number")
        return self.text[key].format(value=value, precision=self.decimals)

    def countdown(self, seconds):
        if seconds is None:
            return self.text["unknown"]
        if number(seconds) is None or seconds < 0:
            raise ValueError("invalid countdown")
        minutes = int(seconds // SECONDS_PER_MINUTE)
        hours, minutes = divmod(minutes, 60)
        days, hours = divmod(hours, 24)
        if days:
            return self.text["days_hours"].format(days=days, hours=hours)
        return (self.text["hours_minutes"].format(hours=hours, minutes=minutes)
                if seconds >= SECONDS_PER_MINUTE else self.text["less_than_minute"])

    def chart(self, spent, expected):
        if spent is None or expected is None:
            return ""
        if percent(spent) is None or percent(expected) is None:
            raise ValueError("invalid chart percentage")
        start, observation, reset, quota = self.chart_labels
        chart = (
            f'xychart\n'
            f'    x-axis ["{start}", "{observation}", "{reset}"]\n'
            f'    y-axis "{quota}" 0 --> {FULL_QUOTA}\n'
            f'    bar [0, {spent:.12f}, 0]\n'
            f'    line [0, {expected:.12f}, {FULL_QUOTA}]'
        )
        return (
            f'<figure>\n<pre class="mermaid">{escape(chart, quote=False)}</pre>\n'
            f'<figcaption>{escape(self.text["chart_caption"])}</figcaption>\n</figure>\n'
        )

    def terms(self, fields):
        return "<dl>\n" + "".join(
            f"<dt>{escape(self.text[key])}</dt><dd>{escape(value)}</dd>\n" for key, value in fields
        ) + "</dl>\n"

    def comparison(self, pace):
        if pace is None:
            return self.text["unknown"]
        if pace["delta_points"] is None:
            return self.decimal(pace["expected_pct"], "percentage")
        return self.text["comparison"].format(
            expected=self.decimal(pace["expected_pct"], "percentage"),
            delta=self.decimal(pace["delta_points"], "signed_points"),
            standing=self.text[pace["standing"]],
        )

    def window(self, row):
        text = self.text
        pace = row["even_pace_as_observed"]
        target = row["spend_by"]
        fields = [
            ("spent", self.decimal(row["spent_pct_as_observed"], "percentage")),
            ("remaining", self.decimal(row["remaining_pct_as_observed"], "percentage")),
            ("resets_at", self.date(row["resets_at"])),
            ("time_left", self.countdown(row["seconds_until_reset"])),
            ("even_reference", self.comparison(pace)),
            ("rate_to_reset", self.decimal(row["points_per_day_to_reset"], "daily_points")),
            ("spend_by", self.date(target["at"])),
            ("target_reference", self.comparison(target["as_observed"])),
            ("rate_to_target", self.decimal(target["points_per_day"], "daily_points")),
        ]
        lines = [f'<div>\n<h3>{escape(row["label"])}</h3>\n']
        for finding in (
            row["state"] if row["state"] != "active" else None,
            target["state"] if target["state"] != "ahead_in_time" else None,
            "near_reset" if row["reset_near"] is True else None,
        ):
            if finding is not None:
                lines.append(f"<p>{escape(text[finding])}</p>\n")
        lines.append(self.terms(fields))
        if pace is not None:
            lines.append(self.chart(row["spent_pct_as_observed"], pace["expected_pct"]))
        lines.append("</div>\n")
        return "".join(lines)

    def credits(self, data):
        text = self.text
        count = data["available_count_as_observed"]
        if count is not None and nonnegative_integer(count) is None:
            raise ValueError("invalid credit count")
        confirmation = text["credit_count"].format(count=count) if count is not None else text["unknown"]
        result = [
            f'<h3>{escape(text["reset_credits"])}</h3>\n',
            f"<p>{escape(confirmation)}. {escape(text['credits_' + data['coverage']])}</p>\n",
        ]
        if data["available_as_observed"]:
            if not data["current"]:
                result.append(f'<p>{escape(text["credits_recheck"])}</p>\n')
            result.append("<ul>\n")
            for credit in data["available_as_observed"]:
                expiry = credit["expiry"]
                entry = self.date(credit["expires_at"]) if expiry == "dated" else text["expiry_" + expiry]
                state = credit["deadline_state"]
                note = f" — {text['expiry_' + state]}" if state in ("passed", "near") else ""
                result.append(f"<li>{escape(entry + note)}</li>\n")
            result.append("</ul>\n")
        elif count and not data["current"]:
            result.append(f'<p>{escape(text["credits_recheck"])}</p>\n')
        return "".join(result)

    def subscription(self, row):
        text = self.text
        allowed = row["ordinary_usage_allowed_as_observed"]
        access = "included_allowed" if allowed is True else "included_blocked" if allowed is False else "unknown"
        result = [
            f'<section>\n<h2>{escape(row["label"])}</h2>\n',
            f'<p>{escape(text[row["state"]])}</p>\n',
        ]
        if row["finding"] is not None:
            result.append(f'<p>{escape(text[row["finding"]])}</p>\n')
        fields = [("observed_at", self.date(row["observed_at"]))]
        if "observation_age_seconds" in row:
            age = row["observation_age_seconds"]
            if age is not None and (number(age) is None or age < 0):
                raise ValueError("invalid observation age")
            fields.append(("observation_age", text["unknown"] if age is None else
                           text["age_seconds"].format(seconds=int(age)) if age < SECONDS_PER_MINUTE else
                           self.countdown(age)))
        if row.get("source_kind") is not None:
            fields.append(("observation_source", text["observation_" + row["source_kind"]]))
        fields.append(("access", text[access]))
        result.append(self.terms(fields))
        result.extend(self.window(window) for window in row["windows"])
        result += [self.credits(row["reset_credits"]), "</section>\n"]
        return "".join(result)

    def render(self, report):
        if report["schema"] != REPORT_SCHEMA or not isinstance(report["subscriptions"], list):
            raise ValueError("unsupported usage meter report")
        title = escape(self.text["title"])
        note = escape(self.text["report_stamp"].format(timestamp=self.date(report["report_at"])))
        sections = "".join(self.subscription(row) for row in report["subscriptions"])
        return f'<section class="usage-meter">\n<h1>{title}</h1>\n<p>{note}</p>\n{sections}</section>'


def main():
    parser, arguments = cli()
    try:
        config = load_configuration(arguments.config)
        presentation = Presentation(config["presentation"])
        print(presentation.render(json_object(sys.stdin.buffer.read())))
    except (OSError, KeyError, ValueError, TypeError, AttributeError, ZoneInfoNotFoundError) as error:
        parser.error(type(error).__name__)


if __name__ == "__main__":
    main()
