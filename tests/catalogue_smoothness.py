"""Analytic fixtures for the response smoothness measure and the outlined well."""
from pathlib import Path
import sys
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from catalogue.render import surface_smoothness


class SurfaceChecks(unittest.TestCase):
    def test_monotone_including_steep_transition(self):
        steep = [[0, 1, 90, 91], [0, 1, 95, 99], [0, 1, 99, 100]]
        self.assertEqual(surface_smoothness(steep), (100, None, 0, None))
        self.assertEqual(surface_smoothness([[7]*4]*3), (100, None, 0, None))

    def test_known_reversal_and_axis_order(self):
        # Each row has a net change of 10 over 20 points of total movement.
        grid = [[0, 15, 10, 10]] * 3
        self.assertEqual(surface_smoothness(grid), (50, (0, 1), 5, "row"))
        self.assertEqual(surface_smoothness(list(zip(*grid))), (50, (1, 0), 5, "column"))
        self.assertEqual(surface_smoothness([[100 - 2*x for x in row] for row in grid]),
                         (50, (0, 1), -10, "row"))

    def test_isolated_spike(self):
        grid = [[0]*5 for _ in range(4)]
        grid[2][1] = 120
        self.assertEqual(surface_smoothness(grid), (0, (2, 1), 120, "row"))


if __name__ == "__main__":
    unittest.main()
