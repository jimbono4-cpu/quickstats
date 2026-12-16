"""Check real QuickStats report downloads for numerical and layout regressions.

Run the browser test first, then pass its QUICKSTATS_BROWSER_OUT directory.
Uses only the standard library and Poppler (pdftotext and pdfinfo).
"""
import csv
import re
import subprocess
import struct
import sys
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

NS = {'w': 'http://schemas.openxmlformats.org/wordprocessingml/2006/main'}


def read_word(file):
    with ZipFile(file) as archive:
        assert archive.testzip() is None, f'{file}: corrupt Word package'
        tree = ET.fromstring(archive.read('word/document.xml'))
        images = [name for name in archive.namelist() if name.startswith('word/media/')]
        tables = []
        for table in tree.findall('.//w:tbl', NS):
            tables.append([
                [' '.join(n.text or '' for n in cell.findall('.//w:t', NS)).strip()
                 for cell in row.findall('w:tc', NS)]
                for row in table.findall('w:tr', NS)])
        return (' '.join(node.text or '' for node in tree.findall('.//w:t', NS)), tables, images)


def read_pdf(file):
    return subprocess.check_output(['pdftotext', '-layout', str(file), '-'], text=True)


def check_title(text, model, count):
    pattern = rf'Table 2\.\s+{model}.*?N\s*=\s*(\d+)'
    matches = re.findall(pattern, ' '.join(text.split()), re.I)
    assert matches == [str(count)], f'Expected one {model} title with N={count}, found {matches}'


base = Path(sys.argv[1])
binary = base / 'refit_binary'
doc, tabs, images = read_word(binary / 'analysis_report.docx')
pdf = read_pdf(binary / 'analysis_report.pdf')
assert images, 'No figures in binary Word report'
for txt in (doc, pdf):
    assert 'PT001' not in txt and 'patient_id' not in txt, 'IDs included by default'
    assert 'No baseline significance tests' in ' '.join(txt.split()), 'Table 1 footnote absent'
    check_title(txt, 'Risk ratios', 129)
    for pattern in (r'armTreatment.*?\b1\.87\b', r'\bbmi\b', r'\b0\.239\b',
                    r'\b0\.0709\b', r'\b0\.4071\b'):
        assert re.search(pattern, ' '.join(txt.split()), re.I), f'Missing {pattern}'
rr_table = next(t for t in tabs if t and 'RR' in t[0])
arm = next(row for row in rr_table if row[0] == 'armTreatment')
assert arm[rr_table[0].index('RR')] == '1.87', 'Word regression table is stale'
assert any(row[0] == 'bmi' for row in rr_table)
assert any(re.search(r'armTreatment[^\n]*\b1\.87\b', line) for line in pdf.splitlines()), 'PDF table is stale'

survival_doc, survival_tables, survival_images = read_word(base / 'analysis_report.docx')
survival_pdf = read_pdf(base / 'analysis_report.pdf')
assert len(survival_images) >= 2, 'Survival plot or forest plot absent'
hr_table = next(t for t in survival_tables if t and 'HR' in t[0])
hr_row = next(row for row in hr_table if row[0] == 'armTreatment')
assert hr_row[hr_table[0].index('CI Upper')] == '0.77', 'Double-rounded Cox CI in Word'
assert re.search(r'armTreatment[^\n]*0\.77', survival_pdf), 'Double-rounded Cox CI in PDF'

for txt in (survival_doc, survival_pdf):
    check_title(txt, 'Hazard ratios', 135)
    assert 'Unadjusted survival estimates' in ' '.join(txt.split())
    assert 'Survival is not reported beyond observed follow-up in a group.' in ' '.join(txt.split())
km_table = next(t for t in survival_tables if t and 'At risk' in t[0] and 'Survival' in t[0])
assert {(r[0], float(r[1])) for r in km_table[1:]} == {(g, t) for g in ('Control', 'Treatment') for t in (6, 12, 24)}
km_document = read_pdf(base / 'figure_2.pdf')
assert re.search(r"Kaplan.Meier Survival Curve", km_document).start() > km_document.index("Number at risk")
km_fig = km_document.split('Number at risk', 1)[1]
for arm in ('Control', 'Treatment'):
    assert re.search(rf'\b{arm}\b\s+\d+\s+\d+', km_fig), f'No visible {arm} risk counts'
print('PASS report content: current fit, no default IDs, complete risk-difference row, requested survival values and displayed KM counts')


# Verify actual 600 dpi (pixels and physical resolution), not a filename.
def check_png(data):
    assert data.startswith(b"\x89PNG\r\n\x1a\n")
    width, height = struct.unpack_from(">II", data, 16)
    assert width == 3600 and height > 1800, (width, height)
    offset = 8
    while offset + 8 <= len(data):
        size, tag = struct.unpack_from(">I4s", data, offset)
        if tag == b"pHYs":
            x, y, unit = struct.unpack_from(">IIB", data, offset + 8)
            assert unit == 1 and abs(x * 0.0254 - 600) < 0.01 and x == y
            return width, height
        offset += 12 + size
    raise AssertionError("PNG has no physical resolution metadata")


for kind in ("forest", "km", "roc", "box", "scatter"):
    check_png((base / f"{kind}_600dpi.png").read_bytes())
for folder in (base, binary):
    with ZipFile(folder / "analysis_report.docx") as archive:
        word = ET.fromstring(archive.read("word/document.xml"))
        body = word.find('w:body', NS)
        figure_events = []
        for child in body:
            if child.find('.//w:drawing', NS) is not None:
                figure_events.append("image")
            words = ' '.join(t.text or '' for t in child.findall('.//w:t', NS))
            if re.match(r'^Figure \d+:', words):
                figure_events.append("title")
        assert figure_events and figure_events == ["image", "title"] * (len(figure_events) // 2), figure_events
        layout = word.findall(".//{http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing}extent")
        pngs = [n for n in archive.namelist() if n.startswith("word/media/") and n.endswith(".png")]
        assert len(pngs) == len(layout) > 0, (folder, pngs, layout)
        for n, extent in zip(pngs, layout):
            width, height = check_png(archive.read(n))
            for pixels, key in ((width, "cx"), (height, "cy")):
                ppi = pixels / (int(extent.attrib[key]) / 914400)
                assert 599.9 <= ppi <= 601, (folder, n, key, ppi)
    images = subprocess.check_output(["pdfimages", "-list", str(folder / "analysis_report.pdf")], text=True)
    checked = 0
    for row in images.splitlines()[2:]:
        cols = row.split()
        if len(cols) < 14 or cols[2] != "image":
            continue
        checked += 1
        assert int(cols[3]) == 3600 and min(int(cols[12]), int(cols[13])) >= 599, row
    assert checked == len(pngs), (folder, images, pngs)
vector_images = subprocess.check_output(["pdfimages", "-list", str(base / "figure_2.pdf")], text=True)
assert not vector_images.splitlines()[2:], "Standalone KM PDF is not vector"
print("PASS 600 dpi: individual PNG metadata, PDF placement and Word drawing sizes, vector figures remain vector")
