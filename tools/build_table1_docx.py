import os
from docx import Document
from docx.shared import Pt, Cm
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.enum.section import WD_ORIENT
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

FONT = "Times New Roman"
TBLPT = 9
NOTEPT = 9

doc = Document()
sec = doc.sections[0]
sec.left_margin = sec.right_margin = Cm(2.0)
sec.top_margin = sec.bottom_margin = Cm(2.0)
st = doc.styles["Normal"]
st.font.name = FONT
st.font.size = Pt(11)
st.element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
st.paragraph_format.space_after = Pt(0)
st.paragraph_format.space_before = Pt(0)
st.paragraph_format.line_spacing = 1.0


def rn(p, text, italic=False, bold=False, sub=False, size=TBLPT):
    r = p.add_run(text)
    r.font.name = FONT; r.font.size = Pt(size)
    r.italic = italic; r.bold = bold; r.font.subscript = sub
    r._element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
    return r


def borders(cell, top=None, bottom=None):
    tcPr = cell._tc.get_or_add_tcPr()
    for old in tcPr.findall(qn("w:tcBorders")):
        tcPr.remove(old)
    tb = OxmlElement("w:tcBorders")
    for side, val in (("top", top), ("bottom", bottom)):
        e = OxmlElement(f"w:{side}")
        if val:
            e.set(qn("w:val"), "single"); e.set(qn("w:sz"), str(val))
            e.set(qn("w:space"), "0"); e.set(qn("w:color"), "000000")
        else:
            e.set(qn("w:val"), "nil")
        tb.append(e)
    tcPr.append(tb)


def cell_text(cell, spec, align="center"):
    cell.text = ""
    p = cell.paragraphs[0]
    p.alignment = WD_ALIGN_PARAGRAPH.LEFT if align == "left" else WD_ALIGN_PARAGRAPH.CENTER
    p.paragraph_format.space_after = Pt(2)
    p.paragraph_format.space_before = Pt(2)
    p.paragraph_format.line_spacing = 1.0
    for t, it, sb in spec:
        rn(p, t, italic=it)
        if sb:
            rn(p, sb, italic=False, sub=True)


def tight_margins(t, lr=28):
    tblPr = t._tbl.tblPr
    for old in tblPr.findall(qn("w:tblCellMar")):
        tblPr.remove(old)
    m = OxmlElement("w:tblCellMar")
    for side, v in (("top", 0), ("left", lr), ("bottom", 0), ("right", lr)):
        e = OxmlElement(f"w:{side}")
        e.set(qn("w:w"), str(v)); e.set(qn("w:type"), "dxa"); m.append(e)
    tblPr.append(m)


def fixed_layout(t, widths):
    tblPr = t._tbl.tblPr
    lay = OxmlElement("w:tblLayout"); lay.set(qn("w:type"), "fixed"); tblPr.append(lay)
    grid = t._tbl.find(qn("w:tblGrid"))
    if grid is not None:
        t._tbl.remove(grid)
    grid = OxmlElement("w:tblGrid")
    for w in widths:
        gc = OxmlElement("w:gridCol"); gc.set(qn("w:w"), str(int(w * 567))); grid.append(gc)
    t._tbl.insert(list(t._tbl).index(tblPr) + 1, grid)


def nosplit(t):
    for row in t.rows:
        trPr = row._tr.get_or_add_trPr()
        trPr.append(OxmlElement("w:cantSplit"))


def mk_table(header, rows, widths, group=None):
    t = doc.add_table(rows=1 + len(rows), cols=len(header))
    t.alignment = WD_TABLE_ALIGNMENT.LEFT
    t.autofit = False
    fixed_layout(t, widths)
    tight_margins(t)
    for j, w in enumerate(widths):
        for row in t.rows:
            row.cells[j].width = Cm(w)
    for j, h in enumerate(header):
        cell_text(t.rows[0].cells[j], h, "left" if j == 0 else "center")
        borders(t.rows[0].cells[j], top=8, bottom=4)
    for i, r in enumerate(rows):
        for j, v in enumerate(r):
            cell_text(t.rows[i + 1].cells[j], v, "left" if j == 0 else "center")
            borders(t.rows[i + 1].cells[j], bottom=8 if i == len(rows) - 1 else None)
    if group:
        c0, c1, label = group
        t.add_row()
        new = t.rows[-1]._tr
        t._tbl.remove(new)
        t._tbl.insert(list(t._tbl).index(t.rows[0]._tr), new)
        row = t.rows[0]
        for j, w in enumerate(widths):
            row.cells[j].width = Cm(w)
        merged = row.cells[c0].merge(row.cells[c1])
        cell_text(merged, [(label, False, None)])
        seen = []
        for c in row.cells:
            if c._tc in seen:
                continue
            seen.append(c._tc)
            borders(c, top=8, bottom=4 if c._tc is merged._tc else None)
        for c in t.rows[1].cells:
            borders(c, top=None, bottom=4)
    nosplit(t)
    return t


def para(text, italic=False, bold=False, after=0, before=0, size=11):
    p = doc.add_paragraph()
    p.paragraph_format.space_after = Pt(after)
    p.paragraph_format.space_before = Pt(before)
    p.paragraph_format.line_spacing = 1.0
    rn(p, text, italic=italic, bold=bold, size=size)
    return p


P = lambda s: [(s, False, None)]
I = lambda s: [(s, True, None)]
IS = lambda s, sub: [(s, True, sub)]
PS = lambda s, sub: [(s, False, sub)]

W1 = [5.25, 1.30, 0.70, 1.15, 1.30, 1.45, 1.00, 1.25, 1.55, 1.05]
W2 = [5.25, 1.95, 0.55, 1.75, 1.75, 1.75, 1.15, 1.35, 1.50]

# ---------------------------------------------------------------- title
para("Table 1", bold=True, after=2, size=10)
para("Directed movement and sustained correspondence across the four trials.",
     italic=True, after=10, size=10)

# ---------------------------------------------------------------- panel A
para("Panel A. Sustained correspondence: recurrence episodes", italic=True, after=4, size=9)

hdrA = [P("Trial"), PS("REC", "global"), I("N"),
        P("target"), P("simult."), P("observer"),
        IS("M", "length"), IS("Max", "length"), IS("M", "distance"), IS("M", "nadir")]
rowsA = [
    [P("A  Coupling without convergence"), P("0.08"), P("0"), P("–"), P("–"), P("–"),
     P("–"), P("–"), P("–"), P("–")],
    [P("B  Coupling and convergence"), P("2.75"), P("70"), P("21.3"), P("13.7"), P("13.2"),
     P("28.8"), P("44"), P("0.83"), P("0.66")],
    [P("C  Shared affect"), P("9.19"), P("124"), P("25.8"), P("100.0"), P("22.4"),
     P("41.7"), P("68"), P("0.75"), P("0.56")],
    [P("D  Emotion co-sharing"), P("7.98"), P("203"), P("45.3"), P("43.9"), P("42.6"),
     P("58.6"), P("124"), P("0.66"), P("0.44")],
]
mk_table(hdrA, rowsA, W1, group=(3, 5, "Coverage (%)"))

# ---------------------------------------------------------------- panel B
para("", after=0, before=10)
para("Panel B. Directed movement: approaches in both directions", italic=True, after=4, size=9)

hdrB = [P("Trial"), P("Direction"), I("n"), IS("M", "drop"), IS("M", "length"),
        IS("M", "nadir"), IS("Min", "nadir"), [("% below ε", False, None)],
        P("Time window")]
rowsB = [
    [P("A  Coupling without convergence"), P("target-led"), P("90"), P("1.29 (1.58)"),
     P("29.4 (31.9)"), P("5.99 (0.97)"), P("3.73"), P("0.0"), P("216–352")],
    [P(""), P("observer-led"), P("90"), P("3.13 (3.03)"), P("44.3 (41.0)"),
     P("6.85 (0.72)"), P("6.15"), P("0.0"), P("343–380")],
    [P("B  Coupling and convergence"), P("target-led"), P("90"), P("1.60 (2.31)"),
     P("23.9 (25.7)"), P("0.82 (0.31)"), P("0.28"), P("61.1"), P("102–338")],
    [P(""), P("observer-led"), P("90"), P("4.06 (2.46)"), P("64.3 (38.3)"),
     P("0.84 (0.51)"), P("0.19"), P("75.6"), P("338–380")],
    [P("C  Shared affect"), P("target-led"), P("90"), P("1.07 (1.34)"), P("14.1 (16.0)"),
     P("0.58 (0.24)"), P("0.06"), P("95.6"), P("60–349")],
    [P(""), P("observer-led"), P("90"), P("0.95 (1.19)"), P("12.8 (15.0)"),
     P("0.59 (0.22)"), P("0.06"), P("96.7"), P("4–380")],
    [P("D  Emotion co-sharing"), P("target-led"), P("88"), P("0.45 (0.50)"), P("6.7 (6.5)"),
     P("0.80 (0.55)"), P("0.19"), P("63.6"), P("2–279")],
    [P(""), P("observer-led"), P("84"), P("0.22 (0.15)"), P("4.1 (3.2)"),
     P("0.53 (0.25)"), P("0.25"), P("91.7"), P("9–380")],
]
mk_table(hdrB, rowsB, W2)

# ---------------------------------------------------------------- shared note
p = doc.add_paragraph()
p.paragraph_format.space_before = Pt(8)
p.paragraph_format.line_spacing = 1.0
rn(p, "Note.", italic=True, size=NOTEPT)
rn(p, " Target and observer denote the two positions in the comparison rather than roles; in "
      "trial D their assignment is arbitrary. Panel A. ", size=NOTEPT)
rn(p, "REC", size=NOTEPT); rn(p, "global", sub=True, size=NOTEPT)
rn(p, " is the proportion of all pairs of time points at which the two states lay within the "
      "recurrence radius (ε = 0.98). ", size=NOTEPT)
rn(p, "N", italic=True, size=NOTEPT)
rn(p, " is the number of episodes of at least 20 consecutive recurrence points. The three "
      "coverage columns give the proportion of the interaction covered by episodes of each "
      "direction; they may sum to more than 100 because episodes at different delays overlap in "
      "time. The remaining columns describe the target-led episodes only: their mean and maximum "
      "duration in samples, and the mean and mean minimum lag-corrected distance between the two "
      "states within them. Panel B. An approach is the uninterrupted decrease in distance ending "
      "at the deepest point of a diagonal of the distance matrix, searched over delays of up to "
      "±90 samples. In the target-led direction the observer moves toward a state the target "
      "had occupied earlier; in the observer-led direction the reverse holds. ", size=NOTEPT)
rn(p, "n", italic=True, size=NOTEPT)
rn(p, " is the number of diagonals carrying an approach, ", size=NOTEPT)
rn(p, "M", italic=True, size=NOTEPT); rn(p, "drop", sub=True, size=NOTEPT)
rn(p, " the mean reduction in distance achieved, ", size=NOTEPT)
rn(p, "M", italic=True, size=NOTEPT); rn(p, "length", sub=True, size=NOTEPT)
rn(p, " its mean duration in samples, and ", size=NOTEPT)
rn(p, "M", italic=True, size=NOTEPT); rn(p, "nadir", sub=True, size=NOTEPT)
rn(p, " the mean distance attained at its end, with standard deviations in parentheses. "
      "% below ε is the proportion of approaches whose nadir falls below the recurrence "
      "radius, and the time window gives the first and last sample at which an approach "
      "terminates.", size=NOTEPT)

doc.save(os.path.join(os.path.dirname(__file__), "..", "Table1_illustrative_example.docx"))
print("written")
