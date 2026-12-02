"""Emit one sanitized structured snapshot. Never redeem or make a model request."""
from __future__ import annotations

import json
import os
import signal
import subprocess
import time
from dataclasses import dataclass
from pathlib import Path

from meter import (
    FULL_QUOTA, REPORT_SCHEMA, SECONDS_PER_DAY, SECONDS_PER_HOUR,
    SECONDS_PER_MINUTE, SNAPSHOT_SCHEMA, cli, configured_number,
    configured_path, instant, json_object, load_configuration,
    nonnegative_integer, number, observation_instant, percent, record,
)


@dataclass(frozen=True)
class Window:
    spent: int | float | None
    resets_at: int | None


@dataclass(frozen=True)
class WindowFinding:
    code: str


@dataclass(frozen=True)
class Credit:
    expiry: str
    expires_at: int | None


@dataclass(frozen=True)
class Credits:
    available_count: int | None = None
    details: tuple[Credit, ...] = ()


@dataclass(frozen=True)
class Observation:
    at: int | float | None = None
    allowed: bool | None = None
    windows: dict[str, Window | WindowFinding] | None = None
    credits: Credits = Credits()
    finding: str | None = None

    def window_evidence(self, key, at_report, observation_state):
        return (self.windows or {}).get(key)


@dataclass(frozen=True)
class ClaudeStatuslineObservation(Observation):
    """A passive callback is only evidence for its still-current weekly window."""

    def window_evidence(self, key, at_report, observation_state):
        evidence = super().window_evidence(key, at_report, observation_state)
        if not isinstance(evidence, Window):
            return evidence
        if observation_state != "current":
            return WindowFinding("statusline_not_current")
        if evidence.resets_at <= at_report:
            return WindowFinding("statusline_reset_passed")
        return evidence


@dataclass(frozen=True)
class WindowConfiguration:
    key: str
    label: str
    duration_minutes: int


@dataclass(frozen=True)
class Policy:
    spend_by_hours: int | float
    near_reset_hours: int | float
    credit_alert_minutes: int | float
    maximum_age_seconds: int | float
    pace_tolerance_points: int | float

    @classmethod
    def configured(cls, fields):
        return cls(
            configured_number(fields["spend_by_hours"], "spend_by_hours", 0, float("inf")),
            configured_number(fields["near_reset_hours"], "near_reset_hours", 0, float("inf")),
            configured_number(fields["credit_alert_minutes"], "credit_alert_minutes", 0, float("inf")),
            configured_number(fields["maximum_age_seconds"], "maximum_age_seconds", 0, float("inf")),
            configured_number(fields["pace_tolerance_points"], "pace_tolerance_points", 0, FULL_QUOTA),
        )


def allowance(value):
    return value if type(value) is bool else None


def command_document(directory, settings):
    command = settings["command"]
    if not isinstance(command, list) or not command or not all(
        isinstance(word, str) and word for word in command
    ):
        raise ValueError("invalid configuration: source.command")
    timeout = configured_number(settings["timeout_seconds"], "timeout_seconds",
                                0, float("inf"), include_low=False)
    temporary = settings.get("temporary_directory")
    environment = os.environ.copy()
    if temporary is not None:
        environment["TMPDIR"] = str(configured_path(directory, temporary).resolve())
    # A trusted configuration names the pre-existing read-only program and argv.
    # Its stderr is never forwarded; its stdout is parsed only in memory.
    with subprocess.Popen(command, cwd=directory, env=environment, stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
                          start_new_session=True) as child:
        try:
            reply, _ = child.communicate(timeout=timeout)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(child.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            child.communicate()
            raise
        if child.returncode:
            raise subprocess.CalledProcessError(child.returncode, command)
    return json_object(reply)


def codex_observation(settings, directory, windows, clock):
    try:
        data = command_document(directory, settings)
    except subprocess.TimeoutExpired:
        return Observation(finding="source_timeout")
    except (OSError, subprocess.CalledProcessError):
        return Observation(finding="source_failed")
    except (ValueError, UnicodeError):
        return Observation(finding="source_invalid")
    return decode_codex(data, settings, windows, clock())


def decode_codex(data, settings, windows, at):
    buckets = record(data.get("rateLimitsByLimitId"))
    # Prefer an explicitly configured bucket. Never pick the first returned ID.
    if settings["bucket"] in buckets:
        bucket = record(buckets[settings["bucket"]])
    elif not buckets and settings["accept_legacy_bucket"] is True:
        bucket = record(data.get("rateLimits"))
        bucket_id = bucket.get("limitId")
        if bucket_id is not None and bucket_id != settings["bucket"]:
            bucket = {}
    else:
        bucket = {}
    weekly = {}
    for window in windows:
        matches = [
            part for name in ("primary", "secondary")
            if (part := record(bucket.get(name)))
            and nonnegative_integer(part.get("windowDurationMins")) == window.duration_minutes
        ]
        if len(matches) == 1:
            part = matches[0]
            weekly[window.key] = Window(percent(part.get("usedPercent")), instant(part.get("resetsAt")))
    summary = record(data.get("rateLimitResetCredits"))
    details = summary.get("credits")
    # Credit identifiers may be read into memory to detect duplicates, never emitted.
    candidates = [record(item) for item in details] if isinstance(details, list) else []
    seen = set()
    repeated = set()
    for item in candidates:
        identity = item.get("id")
        if isinstance(identity, str) and identity:
            if identity in seen:
                repeated.add(identity)
            seen.add(identity)
    credits = []
    for item in candidates:
        identity = item.get("id")
        if (item.get("status") != "available" or not isinstance(identity, str)
                or not identity or identity in repeated):
            continue
        expires = instant(item.get("expiresAt"))
        expiry = ("dated" if expires is not None else
                  "no_expiry" if "expiresAt" in item and item["expiresAt"] is None else "unknown")
        credits.append(Credit(expiry, expires))
    return Observation(
        at, allowance(data.get("ordinaryUsageAllowed")), weekly,
        Credits(nonnegative_integer(summary.get("availableCount")), tuple(credits)),
    )


def snapshot_observation(settings, directory, windows, _clock):
    name = settings["path"]
    if name is None:
        return Observation(finding="source_not_configured")
    try:
        data = json_object(configured_path(directory, name).read_text(encoding="utf-8"))
    except OSError:
        return Observation(finding="source_failed")
    except (ValueError, UnicodeError):
        return Observation(finding="source_invalid")
    if data.get("schema") != SNAPSHOT_SCHEMA or data.get("subscription") != settings["subscription"]:
        return Observation(finding="source_invalid")
    at = observation_instant(data.get("observed_at"))
    if at is None:
        return Observation(finding="source_invalid")

    written = record(data.get("windows"))
    scopes = {
        scope.key: Window(percent(row.get("spent_pct")), instant(row.get("resets_at")))
        for scope in windows if (row := record(written.get(scope.key)))
    }
    summary = record(data.get("credits"))
    details = summary.get("available")
    credits = []
    for raw in details if isinstance(details, list) else ():
        row = record(raw)
        expiry = instant(row.get("expires_at"))
        if expiry is not None:
            credits.append(Credit("dated", expiry))
        elif row.get("expiry") == "no_expiry":
            credits.append(Credit("no_expiry", None))
        else:
            credits.append(Credit("unknown", None))
    return Observation(at, allowance(data.get("ordinary_usage_allowed")), scopes,
                       Credits(nonnegative_integer(summary.get("available_count")), tuple(credits)))


def claude_statusline_observation(settings, directory, windows, _clock):
    name = settings["path"]
    if name is None:
        return Observation(finding="source_not_configured")
    try:
        data = json_object(configured_path(directory, name).read_text(encoding="utf-8"))
    except (OSError, RuntimeError):
        return Observation(finding="source_failed")
    except (ValueError, UnicodeError):
        return Observation(finding="source_invalid")
    at = observation_instant(data.get("at"))
    if at is None:
        return Observation(finding="source_invalid")
    weekly = record(record(data.get("rate_limits")).get("seven_day"))
    spent, reset = percent(weekly.get("used_percentage")), instant(weekly.get("resets_at"))
    scope = next(window for window in windows if window.key == settings["window"])
    if not weekly:
        window = WindowFinding("not_reported")
    elif spent is None or reset is None or not reset - scope.duration_minutes * SECONDS_PER_MINUTE <= at < reset:
        window = WindowFinding("statusline_window_invalid")
    else:
        window = Window(spent, reset)
    # The callback does not say whether included use is allowed, model-scoped
    # meters are not in this version's projection, and a window reset is not a credit.
    return ClaudeStatuslineObservation(at=at, windows={scope.key: window})


READERS = {
    "codex_rate_limits": codex_observation,
    "sanitized_snapshot": snapshot_observation,
    "claude_statusline": claude_statusline_observation,
}


def credit_report(credits, now, current, policy):
    available = []
    for credit in sorted(credits.details, key=lambda item: (
        item.expires_at is None, item.expires_at or 0, item.expiry
    )):
        seconds = credit.expires_at - now if credit.expires_at is not None else None
        available.append({
            "expiry": credit.expiry,
            "expires_at": credit.expires_at,
            "deadline_state": (
                None if seconds is None else "passed" if seconds <= 0 else
                "near" if seconds <= policy.credit_alert_minutes * SECONDS_PER_MINUTE else "later"
            ),
        })
    count = credits.available_count
    if count is None:
        coverage = "unverified" if available else "unknown"
    elif len(available) > count:
        coverage = "inconsistent"
    elif len(available) < count or any(row["expiry"] == "unknown" for row in available):
        coverage = "partial"
    else:
        coverage = "complete"
    return {"available_count_as_observed": count, "coverage": coverage,
            "current": current and all(row["deadline_state"] != "passed" for row in available),
            "available_as_observed": available}


def compare(spent, expected, tolerance):
    if spent is None:
        return {"expected_pct": expected, "delta_points": None, "standing": None}
    delta = spent - expected
    return {"expected_pct": expected, "delta_points": delta,
            "standing": "ahead" if delta > tolerance else "behind" if delta < -tolerance else "on_pace"}


def per_day(remaining, seconds, allowed):
    # A target in the past has no future pace. A blocked account is not spendable.
    if remaining is None or seconds <= 0 or allowed is False:
        return None
    return remaining * SECONDS_PER_DAY / seconds


def window_report(scope, evidence, at, now, current, allowed, policy):
    spent, reset = (evidence.spent, evidence.resets_at) if isinstance(evidence, Window) else (None, None)
    remaining = FULL_QUOTA - spent if spent is not None else None
    duration = SECONDS_PER_MINUTE * scope.duration_minutes
    start = reset - duration if reset is not None else None
    active = start is not None and at is not None and start <= at <= now < reset
    reset_seconds = reset - now if current and active else None
    target = reset - policy.spend_by_hours * SECONDS_PER_HOUR if reset is not None else None
    target_valid = start is not None and start < target
    target_period = active and target_valid and current
    target_seconds = target - now if target_period else None
    even = policy_comparison = None
    if active and current:
        elapsed = at - start
        even = compare(spent, FULL_QUOTA * elapsed / duration, policy.pace_tolerance_points)
        if target_valid:
            expected = min(FULL_QUOTA, FULL_QUOTA * elapsed / (target - start))
            policy_comparison = compare(spent, expected, policy.pace_tolerance_points)
    return {
        "key": scope.key, "label": scope.label, "duration_minutes": scope.duration_minutes,
        "state": (
            evidence.code if isinstance(evidence, WindowFinding) else
            "not_reported" if evidence is None else
            "reset_passed" if reset is not None and reset <= now else
            "window_unverified" if reset is None or not active else
            "active" if spent is not None else "usage_unknown"
        ),
        "spent_pct_as_observed": spent, "remaining_pct_as_observed": remaining,
        "resets_at": reset, "seconds_until_reset": reset_seconds,
        "reset_near": (reset_seconds <= policy.near_reset_hours * SECONDS_PER_HOUR
                       if reset_seconds is not None else None),
        "even_pace_as_observed": even,
        "points_per_day_to_reset": (per_day(remaining, reset_seconds, allowed)
                                    if reset_seconds is not None else None),
        "spend_by": {
            "at": int(target) if target_valid else None,
            "as_observed": policy_comparison,
            "state": (
                None if not target_period else
                "met" if remaining == 0 else "passed" if target_seconds <= 0 else "ahead_in_time"
            ),
            "points_per_day": (per_day(remaining, target_seconds, allowed)
                               if target_seconds is not None else None),
        },
    }


def subscriptions(config):
    keys = set()
    for row in config["subscriptions"]:
        key, label = row["key"], row["label"]
        if not isinstance(key, str) or not key or key in keys or not isinstance(label, str) or not label:
            raise ValueError("invalid configuration: subscription identity")
        keys.add(key)
        source = row["source"]
        reader = READERS[source["kind"]]
        if source["kind"] == "sanitized_snapshot" and source["subscription"] != key:
            raise ValueError("invalid configuration: snapshot subscription identity")
        scopes = [WindowConfiguration(**scope) for scope in row["windows"]]
        if (not scopes or len({scope.key for scope in scopes}) != len(scopes)
                or any(not isinstance(scope.key, str) or not scope.key
                       or not isinstance(scope.label, str) or not scope.label
                       or not nonnegative_integer(scope.duration_minutes)
                       or scope.duration_minutes > 253402300799 // SECONDS_PER_MINUTE for scope in scopes)):
            raise ValueError("invalid configuration: window identity or duration")
        if source["kind"] == "claude_statusline" and source["window"] not in {scope.key for scope in scopes}:
            raise ValueError("invalid configuration: statusline weekly window identity")
        yield key, label, source, reader, scopes


def make_report(config, directory, clock=time.time):
    policy = Policy.configured(config["policy"])
    configured = list(subscriptions(config))  # validate roster before provider operations
    observations = [(key, label, source["kind"], scopes, reader(source, directory, scopes, clock))
                    for key, label, source, reader, scopes in configured]
    now = clock()
    rows = []
    for key, label, source_kind, scopes, observation in observations:
        at = observation.at
        age = None if at is None or at > now else now - at
        state = (
            "unavailable" if at is None else "clock_mismatch" if age is None else
            "stale" if age > policy.maximum_age_seconds else "current"
        )
        current = state == "current"
        rows.append({
            "key": key, "label": label, "state": state, "finding": observation.finding,
            "observed_at": at, "observation_age_seconds": age, "source_kind": source_kind,
            "ordinary_usage_allowed_as_observed": observation.allowed,
            "windows": [window_report(scope, observation.window_evidence(scope.key, now, state),
                                      at, now, current, observation.allowed, policy) for scope in scopes],
            "reset_credits": credit_report(observation.credits, now, current, policy),
        })
    return {"schema": REPORT_SCHEMA, "report_at": now, "subscriptions": rows}


def main():
    parser, arguments = cli()
    try:
        path = arguments.config.resolve()
        config = load_configuration(path)
        report = make_report(config, path.parent)
        print(json.dumps(report, ensure_ascii=False, allow_nan=False, indent=2))
    except (OSError, ValueError, KeyError, TypeError, OverflowError) as error:
        # Do not echo arbitrary configuration values or provider diagnostics.
        parser.error(type(error).__name__)


if __name__ == "__main__":
    main()
