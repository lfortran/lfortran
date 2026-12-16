#!/usr/bin/env python3
"""Exercise asdl_cpp.py code generation."""

from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


GENERATOR = Path(__file__).resolve().parents[2] / "libasr" / "asdl_cpp.py"


class TestAsdlCpp(unittest.TestCase):
    def test_deserialize_product_identifier_sequence(self):
        with tempfile.TemporaryDirectory() as temporary:
            directory = Path(temporary)
            asdl_path = directory / "test.asdl"
            out_header = directory / "asr.h"
            asdl_path.write_text(
                "module ASR {\n"
                "    unit = TranslationUnit(symbol_table symtab, node* items)\n"
                "    pair = (identifier* names, identifier* aliases)\n"
                "}\n",
                encoding="utf-8",
            )
            subprocess.run(
                [sys.executable, str(GENERATOR), str(asdl_path), str(out_header)],
                check=True,
            )
            deser = (directory / "asr_deserialization_visitor.h").read_text(
                encoding="utf-8"
            )
            start = deser.index("pair_t deserialize_pair() {")
            end = deser.index("return x;", start)
            body = deser[start:end]

            self.assertNotIn("Vec<char*> v_names;", body)
            self.assertNotIn("Vec<char*> v_aliases;", body)
            self.assertEqual(body.count("Vec<char*> v;"), 2)
            self.assertEqual(body.count("v.reserve(al, n);"), 2)
            self.assertEqual(
                body.count("v.push_back(al, self().read_cstring());"), 2
            )
            self.assertIn("x.m_names = v.p;", body)
            self.assertIn("x.n_names = v.n;", body)
            self.assertIn("x.m_aliases = v.p;", body)
            self.assertIn("x.n_aliases = v.n;", body)


if __name__ == "__main__":
    unittest.main()
