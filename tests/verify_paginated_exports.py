"""Verify artifacts produced by validate_paginated_exports_browser.js (requires Poppler)."""
import re
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile
from xml.etree import ElementTree as ET

p = Path(sys.argv[1])
pdf = p / "report.pdf"
pages = subprocess.check_output(["pdftotext", "-layout", str(pdf), "-"], text=True).split("\f")
assert len(pages) == 5 and not pages[-1].strip()
assert "café" in pages[0]
assert all("Characteristic" in page for page in pages[:3])
ids = re.findall(r"Unique row #(\d+)", "".join(pages))
assert list(map(int, ids)) == list(range(1, 96))
assert "23.9" in pages[2] and "7.1, 40.7" in pages[2] and "Final Table 1 footnote" in pages[2]
assert "Aspect ratio example" in pages[3] and "Figure caption with 95% CI." in pages[3]
images = subprocess.check_output(["pdfimages", "-list", str(pdf)], text=True).splitlines()[2:]
assert len(images) == 2  # RGB PNG and its alpha mask; none on the text/table pages.
for line in images:
    fields = line.split()
    assert fields[0] == "4" and fields[3:5] == ["720", "240"]
    assert fields[12] == fields[13] == "120"  # 6 inch box, preserved aspect ratio.

# Render only the figure page at 72 dpi, so pixels correspond to PDF points.
# The fixture's solid black plot spans 432 points and is wider than any text.
ppm = subprocess.check_output(["pdftoppm", "-f", "4", "-l", "4", "-r", "72",
                               "-singlefile", str(pdf)])
magic, dimensions, depth, pixels = ppm.split(b"\n", 3)
w, h = map(int, dimensions.split())
assert magic == b"P6" and depth == b"255" and len(pixels) == w*h*3
image_rows = [y for y in range(h)
              if pixels[y*w*3:(y+1)*w*3].count(b"\x00") >= 380*3]
assert 140 <= len(image_rows) <= 145
bbox = ET.fromstring(subprocess.check_output(
    ["pdftotext", "-f", "4", "-l", "4", "-bbox", str(pdf), "-"]))
words = bbox.findall(".//{*}word")
title_y = min(float(x.attrib["yMin"]) for x in words if x.text == "Aspect")
caption_y = min(float(x.attrib["yMin"]) for x in words if x.text == "caption")
assert max(image_rows) < title_y < caption_y, (max(image_rows), title_y, caption_y)

with ZipFile(p / "report.docx") as z:
    assert not z.testzip()
    doc = ET.fromstring(z.read("word/document.xml"))
    n = {"w": "http://schemas.openxmlformats.org/wordprocessingml/2006/main"}
    assert len(doc.findall(".//w:tblHeader", n)) == 1
    assert len(doc.findall(".//w:cantSplit", n)) == 97
    paragraphs = doc.findall(".//w:p", n)
    title = next(x for x in paragraphs if any(t.text == "Figure title" for t in x.findall(".//w:t", n)))
    graphic = next(x for x in paragraphs if x.find(".//w:drawing", n) is not None)
    caption = next(x for x in paragraphs if any(t.text == "Figure caption" for t in x.findall(".//w:t", n)))
    assert paragraphs.index(graphic) < paragraphs.index(title) < paragraphs.index(caption)
    assert caption.find("./w:pPr/w:keepNext", n) is None
    assert title.find("./w:pPr/w:keepNext", n) is not None
    assert graphic.find("./w:pPr/w:keepNext", n) is not None
print("Searchable PDF pagination, all rows, final footnote, image geometry and Word pagination markup passed.")
