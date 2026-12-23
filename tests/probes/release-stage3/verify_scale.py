"""Independent streaming scale oracle. No production formatter/arithmetic import.

Usage: python verify_scale.py NATIVE_RUN_DIRECTORY [...]
Checks every exported row/value, record order, null, Unicode and XLSX numeric/text
policy against integer/literal Decimal formulas. Keeps memory bounded at 1M rows.
"""
import csv
import hashlib
import json
import re
import sys
import xml.etree.ElementTree as ET
import zipfile
from decimal import Decimal, getcontext, ROUND_HALF_EVEN
from html.parser import HTMLParser
from pathlib import Path

getcontext().prec = 90
HEADERS = ["ID", "Amount", "Category", "Rate", "Qty", "Notes"]


def expected(i, display=False):
    money = Decimal(i) + Decimal("0.0125")
    qty = None if i % 7 == 0 else Decimal("1234567890.12345678") * (1 if i % 2 else -1)
    if display:
        money = money.quantize(Decimal("0.01"), rounding=ROUND_HALF_EVEN)
        if qty is not None:
            qty = qty.quantize(Decimal("0.01"), rounding=ROUND_HALF_EVEN)
    return [i, None if i % 11 == 0 else i - 500000, "Group" + str(i % 10), money,
            qty, "Unicode \u0928\u092e <&> " + str(i)]


def verify_row(row, i, display=False, types=None):
    wanted = expected(i, display)
    assert len(row) == 6, (i, row)
    for col, (actual, value) in enumerate(zip(row, wanted)):
        if col in (0, 1, 3, 4):
            if actual is None or actual == "":
                number = None
            else:
                number = Decimal(str(actual).replace(",", "") if display else str(actual))
            assert number == value, (i, HEADERS[col], str(value), str(actual))
        else:
            assert actual == value, (i, HEADERS[col], value, actual)
    if types is not None:
        if wanted[4] is not None:
            assert types[4] in ("inlineStr", "s"), (i, "high precision Qty must be text", types)
        assert types[0] == types[3] == "n", (i, "ordinary values must remain numeric", types)


def read_json_rows(path):
    decoder = json.JSONDecoder(parse_float=Decimal)
    with path.open(encoding="utf-8-sig") as f:
        buffer, ended, opened = "", False, False
        while True:
            buffer = buffer.lstrip()
            if not opened and buffer.startswith("["):
                buffer, opened = buffer[1:], True
                continue
            if buffer.startswith(","):
                buffer = buffer[1:]
                continue
            if buffer.startswith("]"):
                return
            try:
                if opened and buffer:
                    value, count = decoder.raw_decode(buffer)
                    buffer = buffer[count:]
                    yield [value.get(k) for k in HEADERS]
                    continue
            except json.JSONDecodeError:
                pass
            chunk = f.read(65536)
            assert chunk, ("Unexpected JSON end", buffer[:100])
            buffer += chunk


class HTMLRows(HTMLParser):
    def __init__(self, callback):
        super().__init__(convert_charrefs=True)
        self.callback, self.row, self.cell, self.in_cell = callback, [], [], False
    def handle_starttag(self, tag, attrs):
        if tag == "tr":
            self.row = []
        if tag == "td":
            self.cell, self.in_cell = [], True
    def handle_data(self, data):
        if self.in_cell:
            self.cell.append(data)
    def handle_endtag(self, tag):
        if tag == "td":
            self.row.append("".join(self.cell))
            self.in_cell = False
        if tag == "tr" and self.row:
            self.callback(self.row)


def xml_rows(path):
    root = None
    for event, el in ET.iterparse(path, events=("start", "end")):
        if root is None:
            root = el
        if event == "end" and el.tag == "row":
            yield [(el.findtext(k) or "") for k in HEADERS]
            root.clear()


def xlsx_rows(path):
    ns = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"
    with zipfile.ZipFile(path) as z, z.open("xl/worksheets/sheet1.xml") as f:
        sheet_data = None
        for event, el in ET.iterparse(f, events=("start", "end")):
            if event == "start" and el.tag == ns + "sheetData":
                sheet_data = el
            if event == "end" and el.tag == ns + "row":
                if el.attrib.get("r") != "1":
                    row, types = [None] * 6, [None] * 6
                    for cell in el:
                        col = ord(re.match(r"[A-Z]", cell.attrib["r"])[0]) - ord("A")
                        typ = cell.attrib.get("t", "n")
                        types[col] = typ
                        if typ == "inlineStr":
                            row[col] = "".join(t.text or "" for t in cell.iter(ns + "t"))
                        else:
                            row[col] = cell.findtext(ns + "v")
                    yield row, types
                sheet_data.clear()


def verify_run(folder):
    result_rows = [json.loads(s) for s in (folder / "results.jsonl").read_text("utf-8-sig").splitlines()]
    runs = [r for r in result_rows if "rows" in r and r["operation"] != "generation"]
    assert runs
    n = runs[0]["rows"]
    m = n // 11
    total = n * (n + 1) // 2 - 500000 * n - (11 * m * (m + 1) // 2 - 500000 * m)
    count = n - m
    average = (Decimal(total) / count).quantize(Decimal("0.00000001"), rounding=ROUND_HALF_EVEN)
    for r in runs:
        assert r["correctness"] != "FAILED", (r["operation"], r.get("error"))
        if r["operation"].startswith("full_aggregation_"):
            values = {v["operationOrdinal"]: v for v in r["actualAggregates"]}
            assert Decimal(values[1]["value"]) == count
            assert Decimal(values[2]["value"]) == total
            assert Decimal(values[4]["value"]) == 1 - 500000
            assert Decimal(values[5]["value"]) == n - 500000 - (1 if n % 11 == 0 else 0)
            if r["numericMode"] == "exact":
                assert Decimal(values[3]["value"]) == average
                assert all(v["nonNullCount"] == count and v["nullCount"] == m for v in values.values())
            else:
                assert abs(Decimal(values[3]["value"]) - Decimal(total) / count) < Decimal("0.00000001")
    verdicts = []
    for suffix in ("csv", "tsv", "txt", "html", "xml", "json", "xlsx"):
        path = folder / ("raw." + suffix)
        count_rows = 0
        def check(row, types=None):
            nonlocal count_rows
            count_rows += 1
            verify_row(row, count_rows, suffix in ("txt", "html"), types)
        if suffix in ("csv", "tsv"):
            with path.open(encoding="utf-8-sig", newline="") as f:
                reader = csv.reader(f, delimiter="," if suffix == "csv" else "\t")
                assert next(reader) == HEADERS
                for row in reader:
                    check(row)
        elif suffix == "txt":
            with path.open(encoding="utf-8-sig") as f:
                next(f)
                ranges = [m.span() for m in re.finditer(r"-+", next(f))]
                assert len(ranges) == 6
                for line in f:
                    check([line[a:b].strip() for a, b in ranges])
        elif suffix == "html":
            parser = HTMLRows(check)
            with path.open(encoding="utf-8-sig") as f:
                for chunk in iter(lambda: f.read(65536), ""):
                    parser.feed(chunk)
            parser.close()
        elif suffix == "xml":
            for row in xml_rows(path):
                check(row)
        elif suffix == "json":
            for row in read_json_rows(path):
                check(row)
        else:
            for row, types in xlsx_rows(path):
                check(row, types)
        assert count_rows == n, (suffix, n, count_rows)
        with path.open("rb") as f:
            digest = hashlib.file_digest(f, "sha256").hexdigest()
        verdicts.append({"format": suffix, "rowsVerified": count_rows, "cellsVerified": count_rows * 6,
                         "bytes": path.stat().st_size, "sha256": digest, "verdict": "PASS"})
    report = {"dataset": runs[0]["actualDatasetClass"], "platform": runs[0]["platform"],
              "sourceRows": n, "expectedSum": str(total), "expectedNonNullCount": count,
              "expectedExactAvgScale8": str(average), "formats": verdicts}
    (folder / "independent-oracle.json").write_text(json.dumps(report, indent=2), encoding="utf-8")
    print(json.dumps({"folder": str(folder), "rows": n, "formats": len(verdicts), "verdict": "PASS"}))


if __name__ == "__main__":
    for arg in sys.argv[1:]:
        verify_run(Path(arg))
