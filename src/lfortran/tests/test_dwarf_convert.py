#!/usr/bin/env python3
"""Exercise the build-time DWARF converter's text and binary outputs."""

from pathlib import Path
import struct
import subprocess
import sys
import tempfile
import unittest


CONVERTER = Path(__file__).resolve().parents[2] / "libasr" / "dwarf_convert.py"


def line_table(directory, filename, rows, separator="\n"):
    return f'''debug_line[0x00000000]
Line table prologue:
include_directories[  1] = "{directory}"
file_names[  1]:
           name: "{filename}"
      dir_index: 1

Address            Line   Column File   ISA Discriminator Flags
------------------ ------ ------ ------ --- ------------- -------------
{rows}
''' + separator


class TestDwarfConvert(unittest.TestCase):
    def convert(self, directory, tables, options=()):
        raw = directory / "raw.txt"
        text = directory / "lines.txt"
        binary = directory / "lines.dat"
        raw.write_text(".debug_line contents:\n" + "".join(tables))
        subprocess.run([sys.executable, str(CONVERTER), *options, str(raw),
                        str(text), str(binary)], check=True)
        metadata = text.read_text().splitlines()
        filename_count = int(metadata[0])
        filenames = metadata[1:filename_count + 1]
        row_count = int(metadata[filename_count + 1])
        data = binary.read_bytes()
        self.assertEqual(len(metadata), filename_count + 2)
        self.assertEqual(len(data), row_count * struct.calcsize("3Q"))
        return filenames, list(struct.iter_unpack("3Q", data))

    def test_unordered_tables_and_sequences(self):
        with tempfile.TemporaryDirectory() as temporary:
            directory = Path(temporary).resolve()
            # Both a later compilation unit and a later sequence start below
            # earlier rows. Equal addresses must retain their original order.
            first = line_table(directory / "first", "source.cpp", '''0x120 30 1 1 0 0 is_stmt
0x130 31 1 1 0 0 end_sequence
0x110 50 1 1 0 0 is_stmt
0x110 20 1 1 0 0 is_stmt
0x115 21 1 1 0 0 end_sequence''')
            second = line_table(directory / "second", "source.cpp", '''0x100 2 1 1 0 0 is_stmt
0x105 0 1 1 0 0
0x120 3 1 1 0 0 is_stmt
0x140 4 1 1 0 0 end_sequence''')
            filenames, rows = self.convert(directory, [first, second])
            self.assertEqual(filenames, [
                str(directory / "first" / "source.cpp"),
                str(directory / "second" / "source.cpp"),
            ])
            self.assertEqual(rows, [
                (0x100, 2, 1),
                (0x110, 50, 0),
                (0x110, 20, 0),
                (0x115, 21, 0),
                (0x120, 30, 0),
                (0x120, 3, 1),
                (0x130, 31, 0),
                (0x140, 4, 1),
            ])

    def test_ordered_rows_preserve_zero_line_and_end_sequence_handling(self):
        with tempfile.TemporaryDirectory() as temporary:
            directory = Path(temporary).resolve()
            table = line_table(directory, "source.cpp", '''0x100 2 1 1 0 0 is_stmt
0x110 0 1 1 0 0
0x120 3 1 1 0 0 end_sequence
0x130 0 1 1 0 0 end_sequence''')
            filenames, rows = self.convert(directory, [table])
            self.assertEqual(filenames, [str(directory / "source.cpp")])
            self.assertEqual(rows, [(0x100, 2, 0), (0x120, 3, 0)])

    def test_tables_without_blank_line_separators(self):
        with tempfile.TemporaryDirectory() as temporary:
            directory = Path(temporary).resolve()
            # llvm-dwarfdump 7 and 8 print no blank line after the rows of a
            # table, such as a Fortran and a C compilation unit.
            first = line_table(directory, "main.f90", '''0x100 2 1 1 0 0 is_stmt
0x110 3 1 1 0 0 end_sequence''', separator="")
            second = line_table(directory, "helper.c", '''0x110 5 1 1 0 0 is_stmt
0x120 6 1 1 0 0 end_sequence''', separator="")
            filenames, rows = self.convert(directory, [first, second])
            self.assertEqual(filenames, [
                str(directory / "main.f90"),
                str(directory / "helper.c"),
            ])
            self.assertEqual(rows, [
                (0x100, 2, 0),
                (0x110, 3, 0),
                (0x110, 5, 1),
                (0x120, 6, 1),
            ])

    def test_keep_paths(self):
        with tempfile.TemporaryDirectory() as temporary:
            directory = Path(temporary).resolve()
            # A Fortran program compiled as `lfortran sub/main.f90 -g` whose
            # line 4 includes `inc/part.inc` (resolved as `sub/inc/part.inc`)
            # and a second compilation unit with a file in the compilation
            # directory. The runtime stacktrace prints these names relative to
            # the current directory, so they must be kept as recorded.
            first = '''debug_line[0x00000000]
Line table prologue:
include_directories[  1] = "sub"
include_directories[  2] = "sub/inc"
file_names[  1]:
           name: "main.f90"
      dir_index: 1
file_names[  2]:
           name: "part.inc"
      dir_index: 2

Address            Line   Column File   ISA Discriminator Flags
------------------ ------ ------ ------ --- ------------- -------------
0x100 3 1 1 0 0 is_stmt
0x110 4 1 2 0 0 is_stmt
0x120 5 1 1 0 0 end_sequence

'''
            second = '''debug_line[0x00000040]
Line table prologue:
file_names[  1]:
           name: "other.f90"
      dir_index: 0

Address            Line   Column File   ISA Discriminator Flags
------------------ ------ ------ ------ --- ------------- -------------
0x130 7 1 1 0 0 is_stmt
0x140 8 1 1 0 0 end_sequence

'''
            filenames, rows = self.convert(directory, [first, second],
                                           ["--keep-paths"])
            self.assertEqual(filenames, [
                "sub/main.f90",
                "sub/inc/part.inc",
                "other.f90",
            ])
            self.assertEqual(rows, [
                (0x100, 3, 0),
                (0x110, 4, 1),
                (0x120, 5, 0),
                (0x130, 7, 2),
                (0x140, 8, 2),
            ])

    def test_sequence_moved_after_later_tables(self):
        with tempfile.TemporaryDirectory() as temporary:
            directory = Path(temporary).resolve()
            # An optimized build can place one sequence of a compilation
            # unit, such as a `.cold` function, after the code of later
            # compilation units.
            first = line_table(directory, "a.f90", '''0x1000 1 0 1 0 0 is_stmt
0x1010 2 0 1 0 0 is_stmt
0x1020 2 0 1 0 0 end_sequence
0x3000 9 0 1 0 0 is_stmt
0x3008 9 0 1 0 0 is_stmt end_sequence''')
            second = line_table(directory, "b.f90", '''0x2000 5 0 1 0 0 is_stmt
0x2004 0 0 1 0 0
0x2010 6 0 1 0 0 end_sequence''')
            filenames, rows = self.convert(directory, [first, second])
            self.assertEqual(filenames, [
                str(directory / "a.f90"),
                str(directory / "b.f90"),
            ])
            self.assertEqual(rows, [
                (0x1000, 1, 0),
                (0x1010, 2, 0),
                (0x1020, 2, 0),
                (0x2000, 5, 1),
                (0x2010, 6, 1),
                (0x3000, 9, 0),
                (0x3008, 9, 0),
            ])


if __name__ == "__main__":
    unittest.main()
