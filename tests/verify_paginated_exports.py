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

with ZipFile(p / "report.docx") as z:
    assert not z.testzip()
    doc = ET.fromstring(z.read("word/document.xml"))
    n = {"w": "http://schemas.openxmlformats.org/wordprocessingml/2006/main"}
    assert len(doc.findall(".//w:tblHeader", n)) == 1
    assert len(doc.findall(".//w:cantSplit", n)) == 97
    paragraphs = doc.findall(".//w:p", n)
    title = next(x for x in paragraphs if any(t.text == "Figure title" for t in x.findall(".//w:t", n)))
    graphic = next(x for x in paragraphs if x.find(".//w:drawing", n) is not None)
    assert title.find("./w:pPr/w:keepNext", n) is not None
    assert graphic.find("./w:pPr/w:keepNext", n) is not None
print("Searchable PDF pagination, all rows, final footnote, image geometry and Word pagination markup passed.")
