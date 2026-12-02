"""Independent REL-045 baseline evaluator: Python stdlib parsers + Decimal.

Reads outputs of the native Delphi exporter. Never authors a workbook or uses
binary floating-point to construct expected values. Exit 1 means precision
defects were reproduced, not that a passing baseline is being asserted.
"""
import csv
import hashlib
import io
import json
import re
import sys
import zipfile
from collections import Counter
from decimal import Decimal, ROUND_HALF_EVEN, localcontext
from html.parser import HTMLParser
from pathlib import Path
import xml.etree.ElementTree as ET


class Table(HTMLParser):
    def __init__(self, text):
        super().__init__()
        self.rows, self.cells, self.cell = [], [], None
        self.feed(text)

    def handle_starttag(self, tag, attrs):
        if tag == "tr":
            self.cells = []
        if tag in ("td", "th"):
            self.cell = ""

    def handle_data(self, data):
        if self.cell is not None:
            self.cell += data

    def handle_endtag(self, tag):
        if tag in ("td", "th") and self.cell is not None:
            self.cells.append(self.cell)
            self.cell = None
        if tag == "tr" and self.cells:
            self.rows.append(self.cells)


def keyed(rows):
    return {str(row[0]): row[1] if len(row) > 1 else None for row in rows}


def records(path):
    suffix = path.suffix
    if suffix in (".csv", ".tsv"):
        rows = list(csv.reader(path.read_text(encoding="utf-8-sig").splitlines(),
                               delimiter="\t" if suffix == ".tsv" else ","))
        return keyed(rows[1:]), {}
    if suffix == ".json":
        rows = json.loads(path.read_text(encoding="utf-8-sig"),
                          parse_float=Decimal, parse_int=Decimal)
        return {str(next(v for k, v in r.items() if k.lower() == "caseid")):
                next(v for k, v in r.items() if k.lower() == "n") for r in rows}, {}
    if suffix == ".xml":
        root = ET.parse(path).getroot()
        result = {}
        for row in root.iter():
            fields = {c.tag.lower(): c.text for c in row}
            if "caseid" in fields and "n" in fields:
                result[fields["caseid"]] = fields["n"]
        return result, {}
    if suffix == ".html":
        return keyed(Table(path.read_text(encoding="utf-8-sig")).rows[1:]), {}
    if suffix == ".txt":
        result = {}
        for line in path.read_text(encoding="utf-8-sig").splitlines():
            found = re.match(r"^(C\d{3})\s+(.*?)\s*$", line)
            if found:
                result[found[1]] = found[2]
        return result, {}
    if suffix == ".xlsx":
        ns = {"s": "http://schemas.openxmlformats.org/spreadsheetml/2006/main"}
        with zipfile.ZipFile(path) as archive:
            root = ET.fromstring(archive.read("xl/worksheets/sheet1.xml"))
            styles = ET.fromstring(archive.read("xl/styles.xml"))
            shared = []
            if "xl/sharedStrings.xml" in archive.namelist():
                shared_root = ET.fromstring(archive.read("xl/sharedStrings.xml"))
                shared = ["".join(t.text or "" for t in item.findall(".//s:t", ns)) for item in shared_root]
            result, cells = {}, {}
            for row in root.findall("s:sheetData/s:row", ns)[1:]:
                values, metadata = [], []
                for cell in row:
                    kind = cell.get("t", "n")
                    text = (cell.findtext("s:is/s:t", namespaces=ns) if kind == "inlineStr"
                            else cell.findtext("s:v", namespaces=ns))
                    if kind == "s" and text is not None:
                        text = shared[int(text)]
                    values.append(text)
                    metadata.append({"reference": cell.get("r"), "type": kind,
                                     "style": cell.get("s", "0"), "storedValue": text})
                result[values[0]] = values[1] if len(values) > 1 else None
                cells[values[0]] = metadata[1] if len(metadata) > 1 else {
                    "reference": "B" + row.get("r", ""), "type": "n", "style": "0",
                    "storedValue": None, "omittedNullCell": True}
            return result, {"cells": cells, "cellXfsCount": len(styles.find("s:cellXfs", ns)),
                            "zipEntries": archive.namelist(),
                            "note": "Stored OOXML checked; Excel application round-trip unavailable"}
    raise ValueError(path)


def dec(value):
    return Decimal(str(value).replace(",", ""))


def evaluate(directory):
    witness = json.loads((directory / "source-witness.json").read_text(encoding="utf-8-sig"))
    assert witness.get("completed"), witness.get("error")
    comparisons, structures = [], {}
    for suite in witness["suites"]:
        folder = directory / suite["name"]
        for source in suite["source"]:
            assert source["sourceVerifiedBeforeExport"]
            expected = source["expectedLiteral"]
            native = source["nativeActual"]
            assert (expected == native == "NULL") or dec(expected) == dec(native)
        for name in ("raw.csv", "raw.tsv", "raw.xml", "raw.json", "raw.xlsx",
                     "raw.html", "raw.txt", "locale.csv", "clipboard.tsv"):
            path = folder / name
            actuals, structure = records(path)
            if structure:
                structures[suite["name"]] = structure
            assert len(actuals) == len(suite["source"]), (path, len(actuals))
            display = name in ("raw.html", "raw.txt", "locale.csv")
            for source in suite["source"]:
                literal, key = source["expectedLiteral"], source["caseId"]
                value = actuals[key]
                with localcontext() as context:
                    context.prec = 100
                    expected = None if literal == "NULL" else Decimal(literal)
                    if expected is not None and display and suite["kind"] != "int64":
                        expected = expected.quantize(Decimal("0.01"), rounding=ROUND_HALF_EVEN)
                    # Existing locale-CSV formula-neutralization may prefix a negative
                    # grouped display value with an apostrophe. Preserve the original
                    # token in evidence; remove only that prefix for numeric comparison.
                    numeric = value[1:] if display and isinstance(value, str) and value.startswith("'") else value
                    observed = None if numeric in (None, "") else dec(numeric)
                    equal = expected == observed
                row = {"suite": suite["name"], "format": name, "caseId": key,
                       "sourceLiteral": literal, "verifiedNative": source["nativeActual"],
                       "contract": "explicit display rounding" if display else "raw numeric value",
                       "expected": None if expected is None else str(expected),
                       "actualToken": None if value is None else str(value), "equal": equal}
                if name == "raw.xlsx":
                    row["xlsxCell"] = structure["cells"][key]
                    significant = len(expected.normalize().as_tuple().digits) if expected is not None else 0
                    row["exceedsExcelDocumented15Digits"] = significant > 15
                comparisons.append(row)
        copied = (folder / "copy-cell.tsv").read_text(encoding="utf-8-sig").strip()
        first = suite["source"][0]
        comparisons.append({"suite": suite["name"], "format": "copy-cell.tsv",
                            "caseId": first["caseId"], "expected": first["expectedLiteral"],
                            "actualToken": copied, "equal": dec(copied) == dec(first["expectedLiteral"])})
    mismatches = [r for r in comparisons if not r["equal"]]
    result = {"platform": witness["platform"], "probeCompleted": True,
              "actualFirebirdServerVersion": witness.get("firebirdActualServerVersion"),
              "sourceRowsVerified": sum(len(s["source"]) for s in witness["suites"]),
              "comparisons": comparisons, "mismatchCount": len(mismatches),
              "mismatchesByFormat": dict(Counter(r["format"] for r in mismatches)),
              "workbookStructures": structures, "excelRoundTrip": "UNAVAILABLE; Excel not registered",
              "files": [{"path": str(p.relative_to(directory)),
                         "sha256": hashlib.sha256(p.read_bytes()).hexdigest(), "bytes": p.stat().st_size}
                        for p in sorted(directory.rglob("*")) if p.is_file()
                        and p.name not in ("comparison.json", "comparison.csv")]}
    (directory / "comparison.json").write_text(json.dumps(result, indent=2), encoding="utf-8")
    with (directory / "comparison.csv").open("w", newline="", encoding="utf-8") as stream:
        keys = ["suite", "format", "caseId", "sourceLiteral", "verifiedNative", "contract",
                "expected", "actualToken", "equal"]
        writer = csv.DictWriter(stream, fieldnames=keys, extrasaction="ignore")
        writer.writeheader()
        writer.writerows(comparisons)
    print(json.dumps({k: result[k] for k in ("platform", "sourceRowsVerified", "mismatchCount",
                                           "mismatchesByFormat", "actualFirebirdServerVersion")}))
    return bool(mismatches)


if __name__ == "__main__":
    outcomes = [evaluate(Path(p)) for p in sys.argv[1:]]
    sys.exit(1 if any(outcomes) else 0)
