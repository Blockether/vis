"""Check ownership of live atoms, packed data and file gaps."""

from pathlib import Path
import runpy
import struct
import tempfile
import unittest

TOOL = runpy.run_path(str(Path(__file__).resolve().parents[2] / "tools/size/size-link-map"))


class Ownership(unittest.TestCase):
    def test_owner_uses_rust_and_native_object_evidence(self):
        owner = TOOL["owner"]
        self.assertEqual(owner("sqlite3_open", "/liblibsqlite3_sys-deadbeef.rlib(sqlite3.o)"), "sqlite")
        self.assertEqual(owner("foo", "/libring-deadbeef.rlib(p256.o)"), "ring")
        self.assertEqual(owner("core::fmt::write", "gcc.o"), "core")
        self.assertEqual(owner("anon.1", "/libtokio-deadbeef.rlib(tokio.o)"), "tokio")
        self.assertEqual(owner("anon.2", "fat-lto.o"), TOOL["UNKNOWN"])

    def test_archive_collision_is_not_one_crate(self):
        names = [b"anon." + n * 32 + b".0" for n in (b"a", b"b")]
        with tempfile.TemporaryDirectory() as root:
            path = Path(root)
            (path / "libtokio-deadbeef.rlib").write_bytes(b"\0".join(names))
            (path / "libtokio-cafebabe.rlib").write_bytes(names[0])
            (path / "libcore-cafebabe.rlib").write_bytes(names[1])
            modules = TOOL["archive_owners"]([path])
        owner = TOOL["owner"]
        self.assertEqual(owner(names[0].decode(), "thin.o", modules), "tokio")
        self.assertEqual(owner(names[1].decode(), "fat.o", modules), TOOL["UNKNOWN"])
        self.assertEqual(owner("literal string: JoinError::Panic", "fat.o"), TOOL["UNKNOWN"])

    def test_module_index_survives_rebuilds_but_only_for_its_image(self):
        index = TOOL["module_owners"]
        module = b"e" * 32
        with tempfile.TemporaryDirectory() as root:
            path = Path(root)
            image = path / "vis"
            image.write_bytes(b"first build")
            archive = path / "libtokio-deadbeef.rlib"
            archive.write_bytes(b"anon." + module + b".0")
            old = index(image, [path], None, path / "old")
            archive.write_bytes(b"changed modules")
            saved = path / "old-modules.json"
            self.assertEqual(index(image, [], saved, None), old)
            image.write_bytes(b"new link")
            with self.assertRaisesRegex(ValueError, "different image"):
                index(image, [], saved, None)

    def test_arm64_outlines_follow_direct_calls_and_merge_owners(self):
        unknown = TOOL["UNKNOWN"]
        atoms = {(100, 4): ("tokio::run", "tokio", "tokio.o", ""),
                 (104, 8): ("_OUTLINED_FUNCTION_1", unknown, "lto.o", ""),
                 (112, 4): ("_OUTLINED_FUNCTION_2_41", unknown, "lto.o", ""),
                 (116, 4): ("_OUTLINED_FUNCTION_4_62", unknown, "lto.o", ""),
                 (120, 4): ("std::run", "std", "std.o", ""),
                 (124, 4): ("_OUTLINED_FUNCTION_4", unknown, "lto.o", "")}
        # Calls from Tokio reach outlines 1, 2 and 3. Std calls only outline 3.
        text = struct.pack("<7I", 0x94000001, 0x94000002, 0x14000002,
                           0xD65F03C0, 0xD65F03C0, 0x97FFFFFF, 0xD65F03C0)
        users = TOOL["outline_owners"]((100, text), atoms)
        self.assertEqual(users[116], {"tokio", "std"})
        self.assertEqual([atoms[key][1] for key in [(104, 8), (112, 4), (116, 4), (124, 4)]],
                         ["tokio", "tokio", TOOL["SHARED"], unknown])

    def test_arm64_literal_references_keep_unproven_origins_explicit(self):
        unknown = TOOL["UNKNOWN"]
        text, const = TOOL["TEXT"], "__TEXT,__cstring"
        atoms = {
            text: {(0x1000, 8): ("tokio::run", "tokio", "tokio.o", ""),
                   (0x1008, 8): ("std::run", "std", "std.o", "")},
            const: {(0x2080, 8): ("literal string: token", unknown, "lto.o", ""),
                    (0x1014, 4): ("literal string: common", unknown, "lto.o", ""),
                    (0x1018, 8): ("ltmp1", unknown, "lto.o", "")},
        }
        # tokio computes 0x2080 with ADRP+ADD. std refers to that value too
        # if its ADD uses the right base register. Both use a shared literal.
        self.assertEqual(TOOL["arm64_address"](0x1000, 0xB0000001, 0x91020024), 0x2080)
        self.assertIsNone(TOOL["arm64_address"](0x1000, 0xB0000001, 0x91020044))
        self.assertEqual(TOOL["arm64_address"](0x1000, 0x10FFFFE0, 0), 0xFFC)
        # Use ADR here to check that references into strings count as well.
        code = struct.pack("<4I", 0x10008400, 0x10000080, 0x10000060, 0x10000060)
        counts, users = TOOL["constant_references"]((0x1000, code), atoms)
        self.assertEqual(counts, {"tokio": 8, TOOL["SHARED_CONSTANTS"]: 4})
        self.assertEqual(users[const, 0x1014, 4], {"tokio", "std"})
        self.assertEqual(atoms[const][0x1018, 8][1], unknown)
        _, users = TOOL["constant_references"]((0x1000, code), atoms,
                                               outline_users={0x1000: {"tokio", "alloc"}})
        self.assertEqual(users[const, 0x1014, 4], {"tokio", "std", "alloc"})

    def test_rebased_pointer_references_follow_data_atoms(self):
        unknown = TOOL["UNKNOWN"]
        text, data, strings = TOOL["TEXT"], "__DATA_CONST,__const", "__TEXT,__cstring"
        atoms = {text: {(0x1000, 4): ("std::use_record", "std", "std.o", "")},
                 data: {(0x2000, 8): ("anon.0", unknown, "lto.o", ""),
                        (0x2008, 8): ("anon.1", unknown, "lto.o", ""),
                        (0x2010, 8): ("ltmp1", "tokio", "tokio.o", "")},
                 strings: {(0x3000, 9): ("literal string: backoff", unknown, "lto.o", "")}}
        # ADR reaches the first data atom. One rebase points to the second data
        # atom, which points into the string. Do not follow the aggregate label.
        code = struct.pack("<I", 0x10008000)
        pointers = struct.pack("<QQQ", 0x2008, 0x3002, 0x3000)
        counts, _ = TOOL["constant_references"]((0x1000, code), atoms, {data: (0x2000, pointers)},
                                             [(data, addr) for addr in [0x2000, 0x2008, 0x2010]])
        self.assertEqual(counts, {"std": 9})

    def test_split_jump_tables_checks_the_matching_link(self):
        section, text, unknown = "__TEXT,__const", TOOL["TEXT"], TOOL["UNKNOWN"]
        assembly = """
.section __TEXT,__text,regular,pure_instructions
_work:
.section __TEXT,__const
LJTI1_0:
.byte (LBB1_1-LBB1_2)>>2
.p2align 1, 0x0
LJTI1_1:
.short (LBB1_3-LBB1_4)>>2
l_anon.aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa.0:
"""
        constant = "l_anon.aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa.0"
        atoms = {section: {(100, 4): ("ltmp1", unknown, "lto.o", "ltmp1"),
                           (104, 8): (constant, "core", "lto.o", constant)},
                 text: {(20, 8): ("tokio::run", "tokio", "lto.o", "_work")}}
        with tempfile.TemporaryDirectory() as root:
            asm = Path(root) / "build.s"
            asm.write_text(assembly.replace("aaaaaaaa", "bbbbbbbb"))
            with self.assertRaisesRegex(ValueError, "not in this link"):
                TOOL["split_jump_tables"](asm, atoms, "")
            asm.write_text(assembly)
            TOOL["split_jump_tables"](asm, atoms, "")
        self.assertEqual(atoms[section][100, 1][1], "tokio")
        self.assertEqual(atoms[section][102, 2][1], "tokio")
        self.assertNotIn((100, 4), atoms[section])

    def test_assembly_literals_need_exact_bytes_and_rebased_pointer(self):
        strings, data = "__TEXT,__cstring", "__DATA_CONST,__const"
        unknown = TOOL["UNKNOWN"]
        module = "a" * 32
        labels = [f"l_anon.{module}.{i}" for i in range(2)]
        asm = f"""
.section __TEXT,__cstring,cstring_literals
{labels[0]}:
.asciz "tag"
.section __DATA,__const
{labels[1]}:
.quad {labels[0]}
.asciz "size"
"""
        payloads = {strings: (0x100, b"tag\0"),
                    data: (0x200, struct.pack("<Q", 0x100) + b"size\0")}
        atoms = {strings: {(0x100, 4): ("literal string: tag", unknown, "lto.o", "")},
                 data: {(0x200, 13): ("ltmp6", unknown, "lto.o", "ltmp6")}}
        with tempfile.TemporaryDirectory() as root:
            path = Path(root) / "build.s"
            path.write_text(asm)
            modules = {module.encode(): "tokio"}
            scan = TOOL["attribute_assembly_literals"]
            scan(path, modules, atoms, payloads, [])
            self.assertEqual(atoms[strings][0x100, 4][1], "tokio")
            self.assertEqual(atoms[data][0x200, 13][1], unknown)
            scan(path, modules, atoms, payloads, [(data, 0x200)])
            self.assertEqual(atoms[data][0x200, 13][1], "tokio")

    def test_every_file_byte_appears_exactly_once(self):
        text, const = "__TEXT,__text", "__DATA_CONST,__const"
        sections = [(100, 8, text), (200, 15, const), (300, 3, "__LINKEDIT,__fake")]
        atoms = {text: {(100, 6): ("some", "tokio", "tokio.o", "_some")},
                 const: {(203, 10): ("anon", TOOL["UNKNOWN"], "lto.o", "_anon")}}
        assets = {const: [(205, 4, "crates/gateway/vis-gateway-core/schema.zst")]}
        rows, totals = TOOL["ownership"](sections, atoms, assets, 30)
        self.assertEqual(totals, (8, 15, 7))
        self.assertEqual(dict((name, sizes) for name, *sizes in rows), {
            "tokio": [6, 0, 0], "vis_gateway_core": [0, 4, 0],
            TOOL["UNKNOWN"]: [0, 6, 0], TOOL["LINKER"]: [2, 5, 0],
            TOOL["REMAINDER"]: [0, 0, 7],
        })

    def test_word_pool_matches_exact_layout_and_archive_order(self):
        find = TOOL["word_pool_bounds"]
        a, b, c, d = (b"a" * 16, b"b" * 8, b"c" * 8, b"d" * 4)
        inputs = {16: [("core", a)], 8: [("std", b), ("sqlite", c)], 4: [("std", d)]}
        self.assertEqual(find(a + b + c + d, inputs), (0, 16, 32, 36))
        with self.assertRaisesRegex(ValueError, "do not match"):
            find(a + c + b + d, inputs)
        with self.assertRaisesRegex(ValueError, "do not match"):
            find(a + b + c + d + d, inputs)

    def test_word_pool_uses_shared_source_and_assembly_user_evidence(self):
        module = "a" * 32
        asm = f"""
.section __TEXT,__literal16,16byte_literals
l_anon.{module}.0:
.ascii "abcdefghijklmnop"
.section __TEXT,__literal4,4byte_literals
lCPI1_0:
.long 0x09080706
.section __TEXT,__text,regular,pure_instructions
_scan:
adrp x0, lCPI1_0@PAGE
ldr s0, [x0, lCPI1_0@PAGEOFF]
"""
        with tempfile.TemporaryDirectory() as root:
            path = Path(root) / "build.s"
            path.write_text(asm)
            text = {(0x100, 8): ("tokio::scan", "tokio", "lto.o", "_scan")}
            result = {TOOL["TEXT"]: text}
            a = b"abcdefghijklmnop"
            b = bytes([6, 7, 8, 9])
            TOOL["attribute_word_pool"](path, {16: [("ring", a)]}, {module.encode(): "core"},
                                        result, (0x200, a + b), "")
        atoms = result[TOOL["WORD_POOL"]]
        self.assertEqual(atoms[0x200, 16][1:3], (TOOL["SHARED_CONSTANTS"], "core, ring"))
        self.assertEqual(atoms[0x210, 4][1:3], ("tokio", "tokio"))

    def test_nonzero_gap_and_merged_pool_are_not_padding(self):
        const, pool = "__TEXT,__const", TOOL["WORD_POOL"]
        rows, _ = TOOL["ownership"]([(0x100, 1, const), (0x200, 4, pool)], {}, {}, None,
                                    {const: (0x100, b"x"), pool: (0x200, b"\0" * 4)})
        self.assertEqual(rows, [(TOOL["UNKNOWN"], 0, 5, 0)])

    def test_linker_stub_instructions_count_as_text(self):
        section = "__TEXT,__stubs"
        rows, totals = TOOL["ownership"]([(0x10, 4, section)], {}, {}, 8,
                                         {section: (0x10, b"jump")})
        self.assertEqual(totals, (4, 0, 4))
        self.assertIn((TOOL["LINK_STUBS"], 4, 0, 0), rows)

    def test_complete_report_rejects_unowned_atoms(self):
        check = TOOL["check_complete"]
        rows = [("tokio", 8, 2, 0), (TOOL["SHARED"], 4, 0, 0),
                (TOOL["LINKER"], 2, 1, 0), (TOOL["REMAINDER"], 0, 0, 3)]
        check(rows)
        with self.assertRaisesRegex(ValueError, "1 text and 2 constant bytes"):
            check([*rows, (TOOL["UNKNOWN"], 1, 2, 0)])

    def test_shared_contents_do_not_get_one_asset_owner(self):
        const = "__TEXT,__const"
        assets = {const: [(203, 2, "crates/gateway/vis-gateway-core/a"), (203, 2, "crates/wire/vis-codec/b")]}
        rows, _ = TOOL["ownership"]([(203, 2, const)], {}, assets, None)
        self.assertEqual(rows, [(TOOL["SHARED_CONSTANTS"], 0, 2, 0)])
