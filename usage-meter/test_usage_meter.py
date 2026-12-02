"""Black-box fixture tests: neither the real helper nor a provider is run."""
import copy
import json
import subprocess
import sys
import time
import unittest
from html.parser import HTMLParser
from pathlib import Path
from tempfile import TemporaryDirectory

HERE = Path(__file__).resolve().parent
SETTINGS = json.loads((HERE / "usage-meter.example.json").read_text())
DAY = 86400


class ChartElements(HTMLParser):
    def __init__(self):
        super().__init__()
        self.tags = []

    def handle_starttag(self, tag, attrs):
        self.tags.append((tag, dict(attrs)))

    def attributes(self, tag, class_name):
        return [attrs for name, attrs in self.tags if name == tag and attrs.get("class") == class_name]


class UsageMeterTest(unittest.TestCase):
    def setUp(self):
        scratch = TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        self.config = copy.deepcopy(SETTINGS)
        self.config["presentation"]["stylesheet"] = str(HERE / self.config["presentation"]["stylesheet"])
        self.config["subscriptions"][0]["source"] = {
            "kind": "sanitized_snapshot", "subscription": "claude", "path": None,
        }
        self.now = int(time.time())
        self.snapshot = {
            "schema": "usage-observation/v1", "subscription": "claude",
            "observed_at": self.now, "ordinary_usage_allowed": True,
            "windows": {"week": {"spent_pct": 50, "resets_at": self.now + 3 * DAY}},
        }
        self.codex = {
            "ordinaryUsageAllowed": True,
            "rateLimitsByLimitId": {
                "other": {"primary": {"usedPercent": 92, "resetsAt": self.now + DAY,
                                      "windowDurationMins": 10080}},
                "codex": {
                    "primary": {"usedPercent": 98, "resetsAt": self.now + 3600,
                                "windowDurationMins": 300},
                    "secondary": {"usedPercent": 60.25, "resetsAt": self.now + 3 * DAY,
                                  "windowDurationMins": 10080},
                },
            },
            "rateLimitResetCredits": {"availableCount": 0, "credits": []},
        }

    def called(self, entry, *, input=None, check=True):
        settings = self.root / "config.json"
        settings.write_text(json.dumps(self.config), encoding="utf-8")
        completed = subprocess.run(
            [sys.executable, "-B", str(HERE / entry), "--config", str(settings)],
            input=input, text=True, capture_output=True, check=check, timeout=10,
        )
        return completed

    def source(self, payload):
        mock = self.root / "codex.json"
        mock.write_text(json.dumps(payload), encoding="utf-8")
        # A deterministic child deliberately echoes a private-looking diagnostic.
        executable = (
            "from pathlib import Path; import sys; "
            "print('PRIVATE-DIAGNOSTIC',file=sys.stderr); print(Path(sys.argv[1]).read_text())"
        )
        self.config["subscriptions"][1]["source"]["command"] = [sys.executable, "-c", executable, mock.name]

    def supply_snapshot(self):
        path = self.root / "owner-snapshot.json"
        path.write_text(json.dumps(self.snapshot), encoding="utf-8")
        self.config["subscriptions"][0]["source"]["path"] = path.name

    def statusline(self, *, at=None, reset=None, used=31.5):
        source = copy.deepcopy(SETTINGS["subscriptions"][0]["source"])
        source["path"] = "statusline.json"
        self.config["subscriptions"][0]["source"] = source
        fields = {"used_percentage": used, "resets_at": reset if reset is not None else self.now + 2 * DAY}
        (self.root / source["path"]).write_text(json.dumps({
            "at": self.now - 48.25 if at is None else at,
            "rate_limits": {
                "seven_day": fields,
                "five_hour": {"used_percentage": 40, "resets_at": self.now + 300},
                "weekly_scoped": {"used_percentage": 90, "resets_at": self.now + DAY},
            },
            "account": "PRIVATE-ACCOUNT",
            "unused_limit_reset": {"id": "PRIVATE-RESET", "expires_at": self.now + DAY},
        }), encoding="utf-8")

    def test_statusline_projects_only_weekly_usage_and_age(self):
        self.statusline()
        report = self.reading()
        claude = report["subscriptions"][0]
        week, scoped = claude["windows"]
        self.assertEqual(claude["state"], "current")
        self.assertEqual(claude["source_kind"], "claude_statusline")
        self.assertEqual(claude["observed_at"], self.now - 48.25)
        self.assertEqual(claude["observation_age_seconds"], report["report_at"] - claude["observed_at"])
        self.assertEqual(week["spent_pct_as_observed"], 31.5)
        self.assertEqual(week["remaining_pct_as_observed"], 68.5)
        self.assertEqual(week["resets_at"], self.now + 2 * DAY)
        self.assertEqual(scoped["state"], "not_reported")
        self.assertIsNone(scoped["spent_pct_as_observed"])
        self.assertIsNone(claude["ordinary_usage_allowed_as_observed"])
        self.assertEqual(claude["reset_credits"]["coverage"], "unknown")
        self.assertIsNone(claude["reset_credits"]["available_count_as_observed"])
        self.assertNotIn("PRIVATE", json.dumps(report))
        rendered = self.called("usage-render.py", input=json.dumps(report)).stdout
        self.assertIn("Observation age at snapshot", rendered)
        self.assertIn(f'{int(claude["observation_age_seconds"])}s', rendered)
        self.assertEqual(rendered.count('<svg class="dial"'), 2)

    def assert_unknown_statusline_week(self, claude, state):
        week = claude["windows"][0]
        self.assertEqual(week["state"], state)
        for field in ("spent_pct_as_observed", "resets_at", "even_pace_as_observed",
                      "remaining_pct_as_observed", "seconds_until_reset", "points_per_day_to_reset"):
            self.assertIsNone(week[field], field)

    def test_statusline_stale_future_and_already_reset_withhold_values(self):
        self.config["policy"]["maximum_age_seconds"] = 60
        self.statusline(at=self.now - 61)
        claude = self.rows()[0]
        self.assertEqual(claude["state"], "stale")
        self.assertGreaterEqual(claude["observation_age_seconds"], 61)
        self.assert_unknown_statusline_week(claude, "statusline_not_current")
        self.statusline(at=self.now + 60)
        claude = self.rows()[0]
        self.assertEqual(claude["state"], "clock_mismatch")
        self.assertIsNone(claude["observation_age_seconds"])
        self.assert_unknown_statusline_week(claude, "statusline_not_current")
        self.statusline(at=self.now - 30, reset=self.now - 10)
        claude = self.rows()[0]
        self.assert_unknown_statusline_week(claude, "statusline_reset_passed")

    def test_statusline_missing_or_malformed_is_unknown(self):
        self.statusline()
        source = self.root / "statusline.json"
        source.unlink()
        claude = self.rows()[0]
        self.assertEqual(claude["finding"], "source_failed")
        self.assert_unknown_statusline_week(claude, "not_reported")
        source.write_text("{invalid", encoding="utf-8")
        claude = self.rows()[0]
        self.assertEqual(claude["finding"], "source_invalid")
        self.assert_unknown_statusline_week(claude, "not_reported")
        for value in (None, True, -1, 101, "38"):
            with self.subTest(value=value):
                self.statusline(used=value)
                self.assert_unknown_statusline_week(self.rows()[0], "statusline_window_invalid")
        self.statusline(reset=0)
        self.assert_unknown_statusline_week(self.rows()[0], "statusline_window_invalid")
        self.statusline(used=0)
        self.assertEqual(self.rows()[0]["windows"][0]["spent_pct_as_observed"], 0)

    def reading(self):
        self.source(self.codex)
        completed = self.called("usage-read.py")
        self.assertEqual(completed.stderr, "")
        return json.loads(completed.stdout)

    def rows(self):
        return self.reading()["subscriptions"]

    def test_week_by_named_bucket_and_duration(self):
        claude, codex = self.rows()
        self.assertEqual(claude["finding"], "source_not_configured")
        week, = codex["windows"]
        self.assertEqual(week["spent_pct_as_observed"], 60.25)
        self.assertEqual(week["remaining_pct_as_observed"], 39.75)
        self.assertAlmostEqual(week["even_pace_as_observed"]["expected_pct"], 100 * 4 / 7, places=2)
        self.assertEqual(week["even_pace_as_observed"]["standing"], "ahead")
        self.assertAlmostEqual(week["points_per_day_to_reset"], 39.75 / 3, places=2)
        self.assertAlmostEqual(week["spend_by"]["as_observed"]["expected_pct"], 100 * 4 / 6, places=2)
        self.assertAlmostEqual(week["spend_by"]["points_per_day"], 39.75 / 2, places=2)

    def test_legacy_primary_week_only_if_unambiguous(self):
        known = self.codex.pop("rateLimitsByLimitId")["codex"]["secondary"]
        self.codex["rateLimits"] = {"primary": known}
        self.assertEqual(self.rows()[1]["windows"][0]["spent_pct_as_observed"], 60.25)
        self.codex["rateLimits"]["secondary"] = known
        self.assertEqual(self.rows()[1]["windows"][0]["state"], "not_reported")

    def test_other_bucket_is_not_the_configured_bucket(self):
        known = self.codex["rateLimitsByLimitId"].pop("codex")
        self.codex["rateLimits"] = known
        self.assertEqual(self.rows()[1]["windows"][0]["state"], "not_reported")

    def test_zero_and_unknown_are_different(self):
        actual = self.codex["rateLimitsByLimitId"]["codex"]["secondary"]
        for value in (False, "0", -1, 101, None, 0):
            with self.subTest(value=value):
                actual["usedPercent"] = value
                week = self.rows()[1]["windows"][0]
                if type(value) is int and value == 0:
                    self.assertEqual(week["remaining_pct_as_observed"], 100)
                else:
                    self.assertIsNone(week["remaining_pct_as_observed"])
                    self.assertEqual(week["state"], "usage_unknown")
                self.assertIsNotNone(week["seconds_until_reset"])
        actual.pop("resetsAt")
        week = self.rows()[1]["windows"][0]
        self.assertEqual(week["spent_pct_as_observed"], 0)
        self.assertIsNone(week["even_pace_as_observed"])

    def test_blocked_is_not_overridden_by_remaining_percent(self):
        self.codex["ordinaryUsageAllowed"] = False
        codex = self.rows()[1]
        self.assertIs(codex["ordinary_usage_allowed_as_observed"], False)
        week = codex["windows"][0]
        self.assertEqual(week["remaining_pct_as_observed"], 39.75)
        self.assertIsNone(week["points_per_day_to_reset"])
        self.assertIsNone(week["spend_by"]["points_per_day"])

    def test_passed_target_positive_rate_to_reset_without_clamp(self):
        self.codex["rateLimitsByLimitId"]["codex"]["secondary"]["resetsAt"] = self.now + 3600
        week = self.rows()[1]["windows"][0]
        self.assertEqual(week["spend_by"]["state"], "passed")
        self.assertEqual(week["spend_by"]["as_observed"]["expected_pct"], 100)
        self.assertIsNone(week["spend_by"]["points_per_day"])
        self.assertGreater(week["points_per_day_to_reset"], 100)
        self.assertTrue(week["reset_near"])

    def test_policy_is_changed_in_config_not_reader(self):
        self.config["policy"]["spend_by_hours"] = 0
        self.config["policy"]["pace_tolerance_points"] = 5
        week = self.rows()[1]["windows"][0]
        self.assertEqual(week["even_pace_as_observed"]["standing"], "on_pace")
        self.assertEqual(week["spend_by"]["at"], week["resets_at"])
        self.assertEqual(week["spend_by"]["as_observed"], week["even_pace_as_observed"])

    def test_scope_identity_and_age_are_independent(self):
        self.snapshot["windows"]["unknown-scope"] = {"spent_pct": 99, "resets_at": self.now + DAY}
        self.snapshot["windows"]["fable-week"] = {"spent_pct": 25, "resets_at": self.now + DAY}
        self.supply_snapshot()
        claude = self.rows()[0]
        self.assertEqual([window["spent_pct_as_observed"] for window in claude["windows"]], [50, 25])
        self.assertEqual(claude["reset_credits"]["coverage"], "unknown")
        self.snapshot["observed_at"] -= 1801
        self.supply_snapshot()
        claude = self.rows()[0]
        self.assertEqual(claude["state"], "stale")
        self.assertEqual(claude["windows"][0]["spent_pct_as_observed"], 50)
        self.assertIsNone(claude["windows"][0]["even_pace_as_observed"])

    def test_snapshot_in_future_or_in_prior_week_is_not_current_pace(self):
        self.snapshot["observed_at"] = self.now + DAY
        self.supply_snapshot()
        self.assertEqual(self.rows()[0]["state"], "clock_mismatch")
        self.snapshot["observed_at"] = self.now - 100
        self.snapshot["windows"]["week"]["resets_at"] = self.now - 50
        self.supply_snapshot()
        window = self.rows()[0]["windows"][0]
        self.assertEqual(window["state"], "reset_passed")
        self.assertIsNone(window["seconds_until_reset"])
        self.assertIsNone(window["points_per_day_to_reset"])

    def test_credits_scrubbed_and_sorted_with_incomplete_count(self):
        credit = lambda identity, **fields: dict(id=identity, status="available", **fields)
        self.codex["rateLimitResetCredits"] = {
            "availableCount": 8,
            "credits": [
                credit("ID-PRIVATE-LATE", expiresAt=self.now + DAY),
                credit("ID-PRIVATE-NEAR", expiresAt=self.now + 1800),
                credit("ID-PRIVATE-NODATE", expiresAt=None),
                credit("ID-PRIVATE-UNKNOWN"),
                credit("ID-PRIVATE-PAST", expiresAt=self.now - 20),
                credit("ID-PRIVATE-DUP", expiresAt=self.now + DAY),
                credit("ID-PRIVATE-DUP", expiresAt=self.now + 2 * DAY),
                {"id": "ID-PRIVATE-USED", "status": "redeemed", "expiresAt": self.now + 5},
            ],
        }
        report = self.reading()
        self.assertNotIn("ID-PRIVATE-", json.dumps(report))
        credits = report["subscriptions"][1]["reset_credits"]
        self.assertEqual(credits["available_count_as_observed"], 8)
        self.assertEqual(credits["coverage"], "partial")
        self.assertFalse(credits["current"])
        details = credits["available_as_observed"]
        self.assertEqual([item["deadline_state"] for item in details], ["passed", "near", "later", None, None])
        self.assertEqual([item["expiry"] for item in details][-2:], ["no_expiry", "unknown"])

    def test_adapters_fail_independently_without_diagnostics(self):
        self.supply_snapshot()
        source = self.config["subscriptions"][1]["source"]
        source["command"] = [sys.executable, "-c", "import sys; print('PRIVATE'); sys.exit(1)"]
        output = self.called("usage-read.py")
        self.assertNotIn("PRIVATE", output.stdout + output.stderr)
        claude, codex = json.loads(output.stdout)["subscriptions"]
        self.assertEqual(claude["state"], "current")
        self.assertEqual(codex["finding"], "source_failed")
        source["command"] = [sys.executable, "-c", 'print(\'{"dup":1,"dup":2}\')']
        self.assertEqual(json.loads(self.called("usage-read.py").stdout)["subscriptions"][1]["finding"],
                         "source_invalid")
        source["command"] = [sys.executable, "-c", "import time; time.sleep(3)"]
        source["timeout_seconds"] = 0.1
        self.assertEqual(json.loads(self.called("usage-read.py").stdout)["subscriptions"][1]["finding"],
                         "source_timeout")

    def test_dashboard_escapes_labels_and_is_standalone(self):
        self.config["subscriptions"][1]["label"] = "</svg><script>bad()</script>"
        read = self.reading()
        rendered = self.called("usage-render.py", input=json.dumps(read)).stdout
        self.assertEqual(rendered, self.called("usage-render.py", input=json.dumps(read)).stdout)
        self.assertIn("&lt;script&gt;", rendered)
        self.assertTrue(rendered.startswith("<!doctype html>"))
        parser = ChartElements()
        parser.feed(rendered)
        self.assertFalse({"script", "img", "link", "p", "dl", "iframe"} & {name for name, _ in parser.tags})
        self.assertEqual(len(parser.attributes("div", "usage-meter-surface")), 1)
        self.assertEqual(len(parser.attributes("article", "subscription")), 2)
        self.assertEqual(len(parser.attributes("svg", "dial")), 2)
        self.assertEqual(len(parser.attributes("svg", "timeline")), 2)
        fills = parser.attributes("path", "dial-fill")
        self.assertEqual([path["stroke-dasharray"] for path in fills], ["60.25 100"])
        self.assertEqual(len(parser.attributes("path", "dial-marker")), 1)
        self.assertEqual(rendered.count('class="dial-number absent"'), 1)
        self.assertIn("default-src 'none'", rendered)

    def test_dashboard_skin_owns_its_palette_and_heading_colors(self):
        rendered = self.called("usage-render.py", input=json.dumps(self.reading())).stdout
        self.assertIn('.usage-meter-surface{--usage-meter-canvas:', rendered)
        self.assertIn('.usage-meter-surface{--panel:', rendered)
        self.assertIn('.usage-meter-surface h1, .usage-meter-surface h2 { margin: 0; color: var(--ink); }', rendered)
        self.assertIn('.usage-meter-surface .measure strong {\n  color: var(--ink);', rendered)
        self.assertNotIn(':root{--usage-meter-canvas:', rendered)
        self.assertNotIn('html { min-height:', rendered)

    def test_dashboard_timeline_uses_exact_elapsed_fraction(self):
        report = self.reading()
        encoded = json.dumps(report)
        output = self.called("usage-render.py", input=encoded).stdout
        parser = ChartElements()
        parser.feed(output)
        marker, = parser.attributes("circle", "timeline-now")
        flag, = parser.attributes("span", "now-label")
        window, = report["subscriptions"][1]["windows"]
        duration = 60 * window["duration_minutes"]
        phase = (report["report_at"] - (window["resets_at"] - duration)) / duration
        geometry = self.config["presentation"]["geometry"]
        width, inset = geometry["timeline-width"], geometry["timeline-inset"]
        expected = inset + phase * (width - 2 * inset)
        self.assertAlmostEqual(float(marker["cx"]), expected, places=5)
        self.assertAlmostEqual(float(flag["style"].split(":")[1][:-1]), 100 * expected / width, places=5)

    def test_dashboard_credits_expiry_and_zero_are_distinct_from_unknown(self):
        self.codex["rateLimitsByLimitId"]["codex"]["secondary"]["usedPercent"] = 0
        self.codex["rateLimitResetCredits"] = {
            "availableCount": 1,
            "credits": [{"id": "PRIVATE-ID", "status": "available", "expiresAt": self.now + DAY}],
        }
        report = self.reading()
        output = self.called("usage-render.py", input=json.dumps(report)).stdout
        parser = ChartElements()
        parser.feed(output)
        self.assertEqual(len(parser.attributes("text", "dial-number absent")), 1)
        self.assertEqual(len(parser.attributes("text", "dial-number")), 1)
        self.assertEqual(len(parser.attributes("li", "credit-chip")), 1)
        self.assertIn("Expires", output)
        self.assertIn(">0%</text>", output)
        self.assertNotIn("PRIVATE-ID", output)

    def test_dashboard_skin_from_configuration_and_no_external_css(self):
        report = self.reading()
        self.config["presentation"]["palettes"]["codex"]["accent"] = "#1234ab"
        style_path = self.root / "test.css"
        style_path.write_text(".dial { width: 199px; }")
        self.config["presentation"]["stylesheet"] = str(style_path)
        rendered = self.called("usage-render.py", input=json.dumps(report)).stdout
        self.assertIn("--accent:#1234ab", rendered)
        self.assertIn(".dial { width: 199px; }", rendered)
        for style in ('.x { background:url("https://invalid.example/a"); }', '</style><script>'):
            with self.subTest(style=style):
                style_path.write_text(style)
                result = self.called("usage-render.py", input=json.dumps(report), check=False)
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual(result.stdout, "")

    def test_renderer_refuses_bad_report_not_partial_html(self):
        read = self.reading()
        read["subscriptions"][1]["windows"][0]["spent_pct_as_observed"] = "1]\nclick inject"
        result = self.called("usage-render.py", input=json.dumps(read), check=False)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "")
        self.assertNotIn("inject", result.stderr)


if __name__ == "__main__":
    unittest.main()
