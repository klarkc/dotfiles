#!/usr/bin/env python3
import importlib.machinery
import importlib.util
import pathlib
import unittest

path = pathlib.Path(__file__).resolve().parents[2] / ".local/bin/vast-qwen4-check"
loader = importlib.machinery.SourceFileLoader("vast_check", str(path))
spec = importlib.util.spec_from_loader(loader.name, loader)
check = importlib.util.module_from_spec(spec)
loader.exec_module(check)


def offer(**changes):
    return {
        "id": 123, "gpu_name": "RTX PRO 6000 S", "gpu_ram": 97887,
        "cpu_ram": 131072, "cpu_arch": "amd64", "num_gpus": 1,
        "rentable": True, "verification": "verified", "reliability": .99,
        "cuda_max_good": 13.2, "disk_space": 120, "direct_port_count": 3,
        "search": {"totalHour": .80},
        "internet_down_cost_per_tb": 1.0, "internet_up_cost_per_tb": 2.0,
    } | changes


class Offers(unittest.TestCase):
    def choose(self, values, **kwargs):
        return check.select(values, kwargs.get("first", 2), kwargs.get("monthly", 100),
                            kwargs.get("hours", 93.5), kwargs.get("starts", 22))

    def test_real_4060_raw_mib_cannot_pass(self):
        self.assertEqual(self.choose([offer(gpu_name="RTX 4060", gpu_ram=8188)]), [])

    def test_synthetic_candidate_and_cost(self):
        row = self.choose([offer()])[0]
        self.assertEqual(row["vram_mib"], 97887)
        self.assertAlmostEqual(row["estimated_first_hour_usd"], .864)
        self.assertEqual(row["estimated_month_usd"], 76.21)

    def test_blackwell_48gb_is_unverified_candidate(self):
        row = self.choose([offer(gpu_name="RTX PRO 5000", gpu_ram=48935)])[0]
        self.assertEqual(row["vram_mib"], 48935)
        self.assertEqual(self.choose([offer(gpu_name="RTX PRO 5000", gpu_ram=73415)])[0]["vram_mib"], 73415)
        self.assertEqual(self.choose([offer(gpu_name="RTX PRO 5000", gpu_ram=62000)]), [])

    def test_unknown_or_expensive_cost_fails_closed(self):
        for value in (None, -1, float("nan"), "1"):
            self.assertEqual(self.choose([offer(internet_down_cost_per_tb=value)]), [])
        self.assertEqual(self.choose([offer()], first=.86), [])
        self.assertEqual(self.choose([offer()], monthly=76), [])
        self.assertEqual(self.choose([offer(search=None)]), [])

    def test_resource_and_state_guards(self):
        for change in ({"cpu_ram": 32000}, {"gpu_ram": 8384512}, {"verification": "unverified"},
                       {"rentable": False}, {"cpu_arch": "arm64"}, {"num_gpus": 2},
                       {"reliability": .98}, {"cuda_max_good": 12.9}):
            self.assertEqual(self.choose([offer(**change)]), [])


if __name__ == "__main__":
    unittest.main()
