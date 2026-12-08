"""Rebuild manuscript.docx from manuscript.md.

Requires pandoc and python-docx. Sets Times New Roman 12 pt, double spacing,
continuous line numbers, and highlights placeholders: [[...]] in yellow,
AUTHOR NOTE: in green. Usage: python3 build_docx.py
"""
import copy
import re
import subprocess

from docx import Document
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Pt

SRC, OUT = "manuscript.md", "manuscript.docx"
subprocess.run(["pandoc", SRC, "-o", OUT], check=True)
d = Document(OUT)

for st in d.styles:
    if st.type != 1:  # paragraph/character styles only
        continue
    rpr = st.element.get_or_add_rPr()
    rf = rpr.find(qn("w:rFonts"))
    if rf is None:
        rf = OxmlElement("w:rFonts")
        rpr.append(rf)
    for a in ("w:ascii", "w:hAnsi", "w:cs", "w:eastAsia"):
        rf.set(qn(a), "Times New Roman")
    for a in ("w:asciiTheme", "w:hAnsiTheme", "w:cstheme", "w:eastAsiaTheme"):
        rf.attrib.pop(qn(a), None)
    if st.name.startswith(("Heading", "Title")):
        st.font.color.rgb = None

names = {s.name for s in d.styles}
for name in ("Normal", "Body Text", "First Paragraph", "Compact"):
    if name in names:
        s = d.styles[name]
        s.font.size = Pt(12)
        s.paragraph_format.line_spacing = 2.0

for sec in d.sections:
    ln = OxmlElement("w:lnNumType")
    ln.set(qn("w:countBy"), "1")
    ln.set(qn("w:restart"), "continuous")
    sec._sectPr.append(ln)

pat = re.compile(r"(\[\[.*?\]\]|AUTHOR NOTE:)")


def highlight(par):
    for run in list(par.runs):
        if not pat.search(run.text):
            continue
        r_el = run._r
        for piece in (p for p in pat.split(run.text) if p):
            new = copy.deepcopy(r_el)
            for t in new.findall(qn("w:t")):
                new.remove(t)
            t = OxmlElement("w:t")
            t.text = piece
            t.set(qn("xml:space"), "preserve")
            new.append(t)
            if pat.fullmatch(piece):
                rpr = new.find(qn("w:rPr"))
                if rpr is None:
                    rpr = OxmlElement("w:rPr")
                    new.insert(0, rpr)
                hl = OxmlElement("w:highlight")
                hl.set(qn("w:val"), "yellow" if piece.startswith("[[") else "green")
                rpr.append(hl)
            r_el.addprevious(new)
        r_el.getparent().remove(r_el)


paragraphs = list(d.paragraphs) + [
    p for t in d.tables for row in t.rows for c in row.cells for p in c.paragraphs
]
for p in paragraphs:
    highlight(p)
for t in d.tables:  # tables single-spaced, 10 pt
    for row in t.rows:
        for c in row.cells:
            for p in c.paragraphs:
                p.paragraph_format.line_spacing = 1.0
                for r in p.runs:
                    r.font.size = Pt(10)
d.save(OUT)
print("Wrote", OUT)
