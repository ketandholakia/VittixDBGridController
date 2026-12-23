"""Independent PDF/raster validation. Requires pypdf, Pillow and pdftoppm.

Usage: python validate_pdf.py PDF_DIRECTORY [PDF_DIRECTORY ...]
Outputs validation.json, page PNGs and a contact sheet in each directory.
"""
import hashlib
import json
import re
import subprocess
import sys
from pathlib import Path

from PIL import Image, ImageDraw
from pypdf import PdfReader


def sha(data):
    return hashlib.sha256(data).hexdigest()


def validate(directory):
    results = []
    thumbnails = []
    for path in sorted(directory.glob("*.pdf")):
        data = path.read_bytes()
        reader = PdfReader(path, strict=True)
        assert not reader.is_encrypted
        assert reader.pdf_header == "%PDF-1.4"
        assert reader.metadata.title.startswith("Vittix grid PDF")
        assert not reader.trailer["/Root"].get("/OpenAction")
        assert len(reader.pages) > 1
        for generation, entries in reader.xref.items():
            if generation == 65535:
                continue
            for obj_id, offset in entries.items():
                if obj_id:
                    assert data[offset:].startswith(f"{obj_id} {generation} obj".encode())
        pages = []
        for number, page in enumerate(reader.pages, 1):
            assert not page.get("/Annots")
            images = page["/Resources"]["/XObject"]
            assert list(images) == ["/Im0"]
            image = images["/Im0"].get_object()
            assert image["/Subtype"] == "/Image"
            assert image["/ColorSpace"] == "/DeviceRGB"
            assert image["/BitsPerComponent"] == 8
            assert image["/Filter"] == "/FlateDecode"
            width, height = int(image["/Width"]), int(image["/Height"])
            rgb = image.get_data()
            assert len(rgb) == width * height * 3
            surface = Image.frombytes("RGB", (width, height), rgb)
            # Blank outer margins and substantial ink in the title region.
            assert surface.getpixel((0, 0)) == (255, 255, 255)
            title = surface.crop((90, 90, width - 90, 160)).convert("L")
            assert title.getextrema()[0] < 128
            assert not page.extract_text().strip(), "Raster output must not pretend to contain searchable text"
            pages.append({"page": number, "media_box": list(map(float, page.mediabox)),
                          "image_pixels": [width, height], "decoded_bytes": len(rgb),
                          "rgb_sha256": sha(rgb)})
        prefix = directory / path.stem
        subprocess.run(["pdftoppm", "-r", "110", "-png", str(path), str(prefix)],
                       check=True, capture_output=True)
        pngs = sorted(p for p in directory.glob(path.stem + "-*.png")
                      if re.fullmatch(re.escape(path.stem) + r"-\d+\.png", p.name))
        assert len(pngs) == len(reader.pages)
        for png in pngs:
            thumb = Image.open(png).convert("RGB")
            thumb.thumbnail((420, 450))
            tile = Image.new("RGB", (440, 485), "#dddddd")
            tile.paste(thumb, ((440 - thumb.width) // 2, 22))
            ImageDraw.Draw(tile).text((8, 465), png.name, fill="black")
            thumbnails.append(tile)
        results.append({"file": path.name, "sha256": sha(data), "bytes": len(data),
                        "title": reader.metadata.title, "pages": pages})
    assert results
    columns = 4
    sheet = Image.new("RGB", (columns * 440, ((len(thumbnails) + columns - 1) // columns) * 485), "white")
    for index, tile in enumerate(thumbnails):
        sheet.paste(tile, ((index % columns) * 440, (index // columns) * 485))
    sheet.save(directory / "contact-sheet.png")
    (directory / "validation.json").write_text(json.dumps(results, indent=2), encoding="utf-8")
    print(directory, [(r["file"], len(r["pages"])) for r in results])


for argument in sys.argv[1:]:
    validate(Path(argument).resolve())
