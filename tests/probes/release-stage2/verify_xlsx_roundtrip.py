"""Compare application-resaved native exports to the original exact witnesses.

Usage: python verify_xlsx_roundtrip.py BASELINE_X86 BASELINE_X64 RESAVED_DIR REPORT_DIR
The caller runs the actual spreadsheet application with an isolated profile.
This script never writes a workbook and never substitutes an XML read for an
application round-trip. Exit 1 records reproduced precision failures.
"""
import hashlib
import json
import sys
import zipfile
from decimal import Decimal
from pathlib import Path

from verify_export_precision import records


def verify(x86, x64, resaved, destination):
    result, hashes = [], []
    destination.mkdir(parents=True, exist_ok=True)
    for source_dir in (x86, x64):
        witness = json.loads((source_dir / "source-witness.json").read_text(encoding="utf-8-sig"))
        platform = witness["platform"]
        short = "x86" if platform == "Win32" else "x64"
        assert witness["completed"]
        for suite in witness["suites"]:
            workbook = resaved / f"{platform}-{suite['name']}.xlsx"
            actuals, structure = records(workbook)
            original, _ = records(source_dir / suite["name"] / "raw.xlsx")
            assert len(actuals) == len(suite["source"])
            for source in suite["source"]:
                key = source["caseId"]
                expected = None if source["expectedLiteral"] == "NULL" else Decimal(source["expectedLiteral"])
                token = actuals[key]
                value = None if token in (None, "") else Decimal(token)
                result.append({"platform": platform, "suite": suite["name"], "caseId": key,
                               "expected": None if expected is None else str(expected),
                               "beforeStored": original[key], "afterStored": token,
                               "equal": expected == value,
                               "afterCellType": structure["cells"][key]["type"]})
            hashes.append({"file": workbook.name,
                           "sha256": hashlib.sha256(workbook.read_bytes()).hexdigest()})
            with zipfile.ZipFile(workbook) as archive:
                for name in ("xl/worksheets/sheet1.xml", "xl/styles.xml",
                             "xl/sharedStrings.xml", "xl/workbook.xml"):
                    if name in archive.namelist():
                        output = destination / short / suite["name"] / name
                        output.parent.mkdir(parents=True, exist_ok=True)
                        output.write_bytes(archive.read(name))
    summary = {"application": "LibreOffice Calc headless; isolated profile",
               "notExcel": True, "workbooks": len(hashes), "rows": result,
               "mismatches": sum(not row["equal"] for row in result),
               "byPlatform": {p: sum(not r["equal"] for r in result if r["platform"] == p)
                              for p in ("Win32", "Win64")}, "binaryHashes": hashes}
    (destination / "comparison.json").write_text(json.dumps(summary, indent=2), encoding="utf-8")
    print(json.dumps({k: summary[k] for k in ("workbooks", "mismatches", "byPlatform")}))
    return summary["mismatches"]


if __name__ == "__main__":
    sys.exit(1 if verify(*(Path(p) for p in sys.argv[1:])) else 0)
