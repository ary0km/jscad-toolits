"""Executable checks for the mechanical AAD rules.

Run from the repository root:

    python3 -m unittest tests.test_aad_rules -v

Each test calls the Lisp that implements the rule, or reads the source
bytes for the ASCII/CRLF constraint. Expected values are the rule
outcomes: circle geometry, inclusive bounds, and tie-breaks. They are
not a second copy of the AutoLISP. Meter/millimeter conversion is not
covered.
"""

from __future__ import annotations

import math
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))

from tests.autolisp import Interpreter, Pair, SelSet, Symbol  # noqa: E402

AAD = ROOT / "aad"
MODULES = (
    "aad-core.lsp",
    "aad-stat.lsp",
    "aad-bg.lsp",
    "aad-gs.lsp",
)


def toolkit():
    interp = Interpreter()
    for name in MODULES:
        interp.load_path(AAD / name)
    return interp


def corner(degrees):
    """Vertex and two unit rays with the given included angle."""
    radians = math.radians(degrees)
    return [
        [0.0, 0.0, 0.0],
        [1.0, 0.0, 0.0],
        [math.cos(radians), math.sin(radians), 0.0],
    ]


def pipe_items(material, diameter=300.0, handle="H"):
    items = [Pair(1000, material)]
    if diameter is not None:
        items.append(Pair(1040, diameter))
    if handle is not None:
        items.append(Pair(1000, handle))
    return items


def xdata(material, diameter=300.0, handle="H"):
    return Pair(-3, [["AADGS", *pipe_items(material, diameter, handle)]])


def line_dxf(p1, p2, material=None, diameter=300.0):
    entity = [
        Pair(0, "LINE"),
        Pair(8, "0"),
        Pair(10, list(p1)),
        Pair(11, list(p2)),
    ]
    if material is not None:
        entity.append(xdata(material, diameter))
    return entity


def pline_dxf(verts, material, diameter):
    entity = [Pair(0, "LWPOLYLINE"), Pair(70, 0), Pair(8, "0")]
    for point, bulge in verts:
        entity.append(Pair(10, list(point)))
        entity.append(Pair(42, float(bulge)))
    entity.append(xdata(material, diameter))
    return entity


class AADRuleTests(unittest.TestCase):
    def test_lisp_sources_are_pure_ascii_crlf(self):
        sources = sorted(AAD.glob("*.lsp"))
        self.assertGreaterEqual(len(sources), 6)
        for path in sources:
            data = path.read_bytes()
            self.assertTrue(data, path.name)
            self.assertFalse(data.startswith(b"\xef\xbb\xbf"), path.name)
            high = [index for index, byte in enumerate(data) if byte > 127]
            self.assertEqual(high, [], f"{path.name} has non-ASCII bytes")
            self._assert_crlf(path.name, data)

    def _assert_crlf(self, name, data):
        self.assertIn(b"\r\n", data, name)
        index = 0
        size = len(data)
        while index < size:
            byte = data[index]
            if byte == 13:
                self.assertLess(index + 1, size, f"{name} has a trailing CR")
                self.assertEqual(data[index + 1], 10, f"{name} has a bare CR")
                index += 2
                continue
            self.assertNotEqual(byte, 10, f"{name} has a bare LF")
            index += 1

    def test_loader_loads_every_sibling_module(self):
        interp = Interpreter()
        entry = AAD / "AAD.lsp"
        interp.set_var("LASTPROMPT", f'(load "{entry}")\n')
        interp.load_path(entry)

        loaded = {name.lower() for name in interp.loaded}
        siblings = {
            path.name.lower()
            for path in AAD.glob("*.lsp")
            if path.name.lower() != "aad.lsp"
        }
        self.assertEqual(
            loaded,
            siblings,
            f"load errors: {interp.load_errors!r}",
        )
        for name in (
            "C:AAD",
            "C:AADTJ",
            "C:AADBG",
            "C:AADGS",
            "C:AADGSTJ",
            "AAD-IN-RANGE",
            "AAD-ELBOW-CLASS",
            "AAD-BG-SEGLEN",
            "AAD-GS-SEGLEN",
        ):
            self.assertTrue(
                interp.call("boundp", Symbol.intern(name)),
                name,
            )

    def test_included_angle_range_is_geometric(self):
        interp = toolkit()

        def gate(degrees):
            return interp.call("aad-in-range", degrees)

        self.assertTrue(gate(90.0))
        self.assertTrue(gate(174.0))
        self.assertTrue(gate(math.nextafter(90.0, 180.0)))
        self.assertTrue(gate(math.nextafter(174.0, 0.0)))
        # 0 decimal places would display these as 90° and 174°, but the
        # geometric value is outside the inclusive interval.
        self.assertIsNone(gate(89.5))
        self.assertIsNone(gate(math.nextafter(90.0, 0.0)))
        self.assertIsNone(gate(174.4))
        self.assertIsNone(gate(math.nextafter(174.0, 200.0)))

        right = self._included_deg(interp, [[0.0, 0.0], [1.0, 0.0], [0.0, 1.0]])
        self.assertAlmostEqual(right, 90.0, delta=1e-9)
        self.assertTrue(gate(right))

        under = self._included_deg(interp, corner(89.5))
        self.assertGreater(under, 89.0)
        self.assertLess(under, 90.0)
        self.assertIsNone(gate(under))

        top = self._included_deg(interp, corner(174.0))
        self.assertAlmostEqual(top, 174.0, delta=1e-6)
        self.assertTrue(gate(top))

        over = self._included_deg(interp, corner(174.4))
        self.assertGreater(over, 174.0)
        self.assertIsNone(gate(over))

    def test_elbow_class_tie_goes_to_larger_bin(self):
        interp = toolkit()

        def kind(deflection):
            return interp.call("aad-elbow-class", deflection)

        self.assertEqual(kind(11.25), 0)
        self.assertEqual(kind(22.5), 1)
        self.assertEqual(kind(45.0), 2)
        self.assertEqual(kind(90.0), 3)
        # Exact midpoints. Distance ties belong to the larger type.
        self.assertEqual(kind(16.875), 1)
        self.assertEqual(kind(33.75), 2)
        self.assertEqual(kind(67.5), 3)
        # Nearest, not a tie: 30° is closer to 22.5° than to 45°.
        self.assertEqual(kind(30.0), 1)
        self.assertEqual(kind(6.0), 0)
        self.assertEqual(kind(60.0), 2)
        self.assertEqual(kind(80.0), 3)
        self.assertEqual(kind(16.874), 0)
        self.assertEqual(kind(16.876), 1)
        self.assertEqual(kind(33.74), 1)
        self.assertEqual(kind(33.76), 2)
        self.assertEqual(kind(67.4), 2)
        self.assertEqual(kind(67.6), 3)

        fuzz = 1e-6
        corners = [
            [[0.0, 0.0], [1.0, 0.0], [0.0, 1.0]],  # 90° included → 90°
            corner(120.0),  # deflection 60° → 45°
            corner(150.0),  # deflection 30° → 22.5°
            corner(170.0),  # deflection 10° → 11.25°
            corner(100.0),  # deflection 80° → 90°
            corner(89.5),  # rounds to 90°, geometric value excluded
            corner(175.0),
            [[0.0, 0.0], [1.0e-9, 0.0], [0.0, 1.0]],  # too short to measure
        ]
        counts = interp.call("aad-count-elbows", corners, fuzz)
        self.assertEqual(list(counts), [1, 1, 1, 2, 5, 3])

    def test_bulged_segment_arc_length(self):
        interp = toolkit()

        def length(p, q, bulge):
            bg = interp.call("aad-bg-seglen", p, q, bulge)
            gs = interp.call("aad-gs-seglen", p, q, bulge)
            self.assertAlmostEqual(bg, gs, delta=1e-12)
            return bg

        straight = length([0.0, 0.0], [3.0, 4.0], 0.0)
        self.assertAlmostEqual(straight, 5.0, delta=1e-12)
        self.assertAlmostEqual(length([0.0, 0.0], [3.0, 4.0], None), 5.0, delta=1e-12)

        # Bulge ±1 on a diameter is a semicircle: arc = π * radius.
        self.assertAlmostEqual(length([0.0, 0.0], [2.0, 0.0], 1.0), math.pi, delta=1e-9)
        self.assertAlmostEqual(length([0.0, 0.0], [2.0, 0.0], -1.0), math.pi, delta=1e-9)
        self.assertAlmostEqual(length([1.0, 2.0], [1.0, 4.0], 1.0), math.pi, delta=1e-9)

        # Quarter circle, radius 1. Bulge is tan(θ/4); arc is π/2.
        quarter = math.tan(math.pi / 8.0)
        chord = math.sqrt(2.0)
        self.assertAlmostEqual(
            length([0.0, 0.0], [chord, 0.0], quarter),
            math.pi / 2.0,
            delta=1e-9,
        )
        # Major arc, 270°, radius 1. Central angle is 4*atan(bulge).
        major = math.tan(3.0 * math.pi / 8.0)
        self.assertAlmostEqual(
            length([0.0, 0.0], [chord, 0.0], major),
            3.0 * math.pi / 2.0,
            delta=1e-9,
        )

    def test_pipe_material_is_q_g_or_pe_stored_uppercase(self):
        interp = toolkit()

        def ask(*answers):
            interp.inputs[:] = list(answers)
            interp.prompts.clear()
            return interp.call("aad-gs-ask-mat")

        self.assertEqual(ask("q"), "Q")
        self.assertEqual(ask("G"), "G")
        self.assertEqual(ask("pe"), "PE")
        self.assertEqual(ask("Pe"), "PE")
        self.assertEqual(ask("  pE  "), "PE")
        self.assertEqual(ask("q "), "Q")

        self.assertEqual(ask("pvc", "Q"), "Q")
        self.assertTrue(interp.prompts)
        self.assertEqual(ask("", "g"), "G")
        self.assertTrue(interp.prompts)
        self.assertEqual(ask("steel", "nope", "pe"), "PE")
        self.assertGreaterEqual(len(interp.prompts), 2)
        self.assertIsNone(ask(None))

        def parsed(material, diameter=300.0, handle="H"):
            return interp.call("aad-gs-as-pipe", pipe_items(material, diameter, handle))

        for material in ("Q", "G", "PE"):
            got = parsed(material, 300.0)
            self.assertEqual(got[0], material)
            self.assertEqual(got[1], 300.0)

        for material in ("q", "g", "pe", "PVC", "pvc", "Q ", ""):
            self.assertIsNone(parsed(material), material)
        self.assertIsNone(parsed("Q", 0.0))
        self.assertIsNone(parsed("Q", -5.0))
        self.assertIsNone(parsed("PE", None))

    def test_quantity_aggregates_by_material_and_diameter(self):
        interp = toolkit()
        specs = [
            line_dxf([0.0, 0.0, 0.0], [2.0, 0.0, 0.0], "G", 100),
            line_dxf([0.0, 0.0, 0.0], [0.0, 4.0, 0.0], "G", 300.0),
            pline_dxf(
                [([0.0, 0.0, 0.0], 1.0), ([2.0, 0.0, 0.0], 0.0)],
                "PE",
                100.0,
            ),
            line_dxf([0.0, 0.0, 0.0], [1.0, 0.0, 0.0], "PE", 100.0),
            line_dxf([0.0, 0.0, 0.0], [3.0, 0.0, 0.0], "Q", 200.0),
            line_dxf([0.0, 0.0, 0.0], [10.0, 0.0, 0.0], "Q", 300),
            line_dxf([0.0, 0.0, 0.0], [5.0, 0.0, 0.0], "Q", 300.0),
            line_dxf([0.0, 0.0, 0.0], [8.0, 0.0, 0.0]),
            line_dxf([0.0, 0.0, 0.0], [8.0, 0.0, 0.0], "PVC", 100.0),
            line_dxf([0.0, 0.0, 0.0], [8.0, 0.0, 0.0], "Q", 0.0),
        ]
        ents = [interp.add_entity(dxf) for dxf in specs]
        packed = interp.call("aad-gs-collect", SelSet(ents))
        rows, skipped = packed
        self.assertEqual(skipped, 3)
        got = [(row[0], row[2], row[1], row[3]) for row in rows]
        self.assertEqual(
            [(label, material) for label, material, _dn, _length in got],
            [
                ("G-DN100", "G"),
                ("G-DN300", "G"),
                ("PE-DN100", "PE"),
                ("Q-DN200", "Q"),
                ("Q-DN300", "Q"),
            ],
        )
        lengths = [row[3] for row in got]
        self.assertAlmostEqual(lengths[0], 2.0, delta=1e-9)
        self.assertAlmostEqual(lengths[1], 4.0, delta=1e-9)
        self.assertAlmostEqual(lengths[2], math.pi + 1.0, delta=1e-9)
        self.assertAlmostEqual(lengths[3], 3.0, delta=1e-9)
        self.assertAlmostEqual(lengths[4], 15.0, delta=1e-9)

    def _included_deg(self, interp, points, fuzz=1e-9):
        radians = interp.call(
            "aad-included", points[0], points[1], points[2], fuzz
        )
        self.assertIsNotNone(radians)
        return interp.call("aad-deg", radians)


if __name__ == "__main__":
    unittest.main()
