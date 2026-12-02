"""Shared data vocabulary and CLI configuration for the usage meter."""
from __future__ import annotations

import argparse
import json
import sys
from datetime import datetime, timezone
from pathlib import Path

VERSION = "0.1.3"
REPORT_SCHEMA = "usage-meter/v1"
SNAPSHOT_SCHEMA = "usage-observation/v1"
SECONDS_PER_MINUTE = 60
SECONDS_PER_HOUR = 3600
SECONDS_PER_DAY = 86400
FULL_QUOTA = 100


def record(value):
    return value if isinstance(value, dict) else {}


def number(value):
    if type(value) in (int, float) and -sys.float_info.max <= value <= sys.float_info.max:
        return value
    return None


def nonnegative_integer(value):
    return value if type(value) is int and value >= 0 else None


def percent(value):
    value = number(value)
    return value if value is not None and 0 <= value <= FULL_QUOTA else None


def observation_instant(value):
    value = number(value)
    return value if value is not None and 0 < value <= 253402300799 else None


def instant(value):
    return observation_instant(value) if type(value) is int else None


def utc(value):
    return datetime.fromtimestamp(value, tz=timezone.utc)


def json_object(text):
    def unique(pairs):
        result = {}
        for key, value in pairs:
            if key in result:
                raise ValueError("duplicate JSON field")
            result[key] = value
        return result

    def invalid(_):
        raise ValueError("non-finite JSON number")

    data = json.loads(text, object_pairs_hook=unique, parse_constant=invalid)
    if not isinstance(data, dict):
        raise ValueError("expected a JSON object")
    return data


def cli():
    parser = argparse.ArgumentParser()
    parser.add_argument("--version", action="version", version=VERSION)
    parser.add_argument("--config", type=Path, required=True)
    return parser, parser.parse_args()


def load_configuration(path):
    return json_object(path.read_text(encoding="utf-8"))


def configured_path(directory, name):
    return directory / Path(name).expanduser()


def configured_number(value, name, low, high, *, include_low=True):
    value = number(value)
    if value is None or not (low <= value <= high if include_low else low < value <= high):
        raise ValueError(f"invalid configuration: {name}")
    return value
