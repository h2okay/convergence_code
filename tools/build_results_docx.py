import re
import os
from docx import Document
from docx.shared import Pt, Cm
from docx.enum.text import WD_ALIGN_PARAGRAPH, WD_LINE_SPACING
from docx.oxml.ns import qn

FONT = "Times New Roman"
SIZE = Pt(12)

doc = Document()
sec = doc.sections[0]
sec.left_margin = sec.right_margin = Cm(2.54)
sec.top_margin = sec.bottom_margin = Cm(2.54)
st = doc.styles["Normal"]
st.font.name = FONT
st.font.size = SIZE
st.element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
pf = st.paragraph_format
pf.line_spacing_rule = WD_LINE_SPACING.DOUBLE
pf.space_after = Pt(0)
pf.space_before = Pt(0)

def emit(p, text):
    """
    Markup:
      *x*        -> italic
      _{sub}     -> subscript (inherits italic of the preceding token if @)
      @M@drop    -> italic M + subscript drop
    """
    i = 0
    tokens = re.split(r"(@[A-Za-z%]+@[A-Za-z]+|#[A-Za-z%]+#[A-Za-z]+|\*[^*]+\*)", text)
    for tk in tokens:
        if not tk:
            continue
        if tk.startswith("@") or tk.startswith("#"):
            mark = tk[0]
            _, base, sub = tk.split(mark)
            r = p.add_run(base); r.italic = (mark == "@")
            r.font.name = FONT; r.font.size = SIZE
            r._element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
            r2 = p.add_run(sub); r2.font.subscript = True
            r2.font.name = FONT; r2.font.size = SIZE
            r2._element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
        elif tk.startswith("*") and tk.endswith("*"):
            r = p.add_run(tk[1:-1]); r.italic = True
            r.font.name = FONT; r.font.size = SIZE
            r._element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
        else:
            r = p.add_run(tk)
            r.font.name = FONT; r.font.size = SIZE
            r._element.rPr.rFonts.set(qn("w:eastAsia"), FONT)

def head(text):
    p = doc.add_paragraph()
    r = p.add_run(text); r.bold = True
    r.font.name = FONT; r.font.size = SIZE
    r._element.rPr.rFonts.set(qn("w:eastAsia"), FONT)

def body(text, indent=True):
    p = doc.add_paragraph()
    if indent:
        p.paragraph_format.first_line_indent = Cm(1.27)
    emit(p, text)

head("Illustrative Example: Results")

body("For an overview of the features extracted from MdCRQA and the process analysis, "
     "please refer to Tables 1 and 2.")

body(
 "In trial A (coupling without convergence) the process is present but does not lead to a "
 "congruent state. Regarding the process indicated by consecutive distance reduction, the "
 "observer’s approaches reduce the distance by @M@drop = 1.29 (*SD* = 1.58) on average over "
 "stretches of around @M@length = 29.4 (*SD* = 31.9) samples, and end at a mean nadir of "
 "@M@nadir = 5.99 (*SD* = 0.97), the closest of them at 3.73, between *t* = 216 and *t* = 352. "
 "None of these directed movements lead into recurrence (% below ε = 0). Approaches in the "
 "observer-led direction are longer and deeper still (@M@drop = 3.13, @M@length = 44.3), but they "
 "are confined to the final quarter of the record (*t* = 343 to 380) and end no closer than 6.15, "
 "so that movement of that kind never occurs while the interaction is unfolding. Regarding the "
 "state, no recurrence occurs within the maximum lag of 90 and accordingly no episodes occur at "
 "all (*N* = 0). The global recurrence rate is #REC#global = 0.08%, reflecting only those points at "
 "which the observer occupies the target’s state some 200 samples later, well beyond the delay "
 "at which one state can still be treated as a response to the other.")

body(
 "In trial B (coupling and convergence) the process is present and leads into a congruent state. "
 "Regarding the process, beginning from an offset in valence and following the target only after "
 "it has moved, the observer’s approaches reduce the distance by @M@drop = 1.60 (*SD* = 2.31) "
 "over stretches of @M@length = 23.9 (*SD* = 25.7) samples, and end at a mean nadir of "
 "@M@nadir = 0.82 (*SD* = 0.31), the closest of them at 0.28, between *t* = 102 and *t* = 338. "
 "Most of these directed movements lead into recurrence (% below ε = 61.1). Approaches in the "
 "observer-led direction also occur and are the deepest recorded in any trial (@M@drop = 4.06, "
 "75.6% below ε), but they terminate exclusively between *t* = 338 and *t* = 380, once the "
 "offset has been closed and both have settled in the same region: they describe the end state "
 "rather than a second, reciprocal movement toward it. Regarding the state, #REC#global = 2.75% "
 "and *N* = 70 episodes occur. Target-led episodes predominate, covering 21.3% of the interaction "
 "against 13.7% simultaneous and 13.2% observer-led (@M@length = 28.8, @Max@length = 44 samples). "
 "Within them the two states reach @M@distance = 0.83 and @M@nadir = 0.66. The ordering in time is "
 "itself informative: the approaches begin well before the target-led episodes they lead into, "
 "which run from *t* = 210 to *t* = 341, while simultaneous and observer-led episodes appear only "
 "afterwards, from *t* = 313 and *t* = 331.")

body(
 "In trial C (shared affect) the congruent state is present throughout, but no process leads into "
 "it. Regarding the process, the approaches are short and shallow in both directions and near "
 "mirror images of one another, reducing the distance by @M@drop = 1.07 (*SD* = 1.34) over "
 "@M@length = 14.1 (*SD* = 16.0) samples in the target-led direction and by @M@drop = 0.95 "
 "(*SD* = 1.19) over @M@length = 12.8 (*SD* = 15.0) samples in the observer-led one, ending at "
 "mean nadirs of @M@nadir = 0.58 (*SD* = 0.24) and @M@nadir = 0.59 (*SD* = 0.22) respectively, the "
 "closest of them at 0.06 in both. Nearly all of them lead into recurrence (% below ε = 95.6 "
 "and 96.7), and unlike in trials A and B they are spread across the entire interaction rather "
 "than gathered at its end. This symmetry is what concurrent synchrony produces: each covers "
 "little ground, because what one approaches it was already close to. Regarding the state, "
 "correspondence is present without movement. The global recurrence rate is the highest of the "
 "four (#REC#global = 9.19%) and *N* = 124 episodes occur. Simultaneous episodes cover the entire "
 "interaction (100.0%) and are by far the longest observed, at a mean of 123.8 samples and a "
 "maximum of 380, the full length of the interaction. Target-led and observer-led episodes also "
 "occur, covering 25.8% and 22.4%, but they are short (*M* = 41.7 and *M* = 25.4 samples) and "
 "their coverage is comparable, which is what autocorrelated signals produce in the absence of a "
 "lead.")

body(
 "In trial D (emotion co-sharing) both a process and a congruent state are present, but the "
 "process runs in both directions and the two analyses divide the labour between them. Regarding "
 "directed movement, the approaches are the shallowest and shortest of the four in either "
 "direction, reducing the distance by @M@drop = 0.45 (*SD* = 0.50) over @M@length = 6.7 "
 "(*SD* = 6.5) samples in the target-led direction and by @M@drop = 0.22 (*SD* = 0.15) over "
 "@M@length = 4.1 (*SD* = 3.2) samples in the observer-led one, with 63.6% and 91.7% of them "
 "ending in recurrence and both spread across the whole interaction (*t* = 2 to 279 and *t* = 9 "
 "to 380). Neither half carries the process here; both register only the small mutual adjustments "
 "of two states that are already congruent, so that read through the approach analysis alone "
 "trial D is indistinguishable from trial C. Regarding the state, the two are separated cleanly. "
 "#REC#global = 7.98% and *N* = 203 episodes occur, and their coverage is distributed almost "
 "evenly across all three directions: 45.3% target-led, 43.9% simultaneous and 42.6% observer-led. "
 "The target-led episodes are the longest of the four trials (@M@length = 58.6, @Max@length = 124) "
 "and the states reached within them are the closest (@M@distance = 0.66, @M@nadir = 0.44). "
 "Decisively, the directions do not overlap in time but alternate: target-led episodes cover 78% "
 "of the first fifty samples and the whole of *t* = 201 to 300, observer-led episodes the whole of "
 "*t* = 101 to 150 and 60% of the final fifty, with simultaneous episodes occupying the hand-overs "
 "between them. Where trial C produces one uninterrupted simultaneous band and short led episodes "
 "on either side of it, trial D produces long led episodes on both sides in succession.")

body(
 "Neither a single coupling estimate nor a comparison of two time points would represent these "
 "sequences. Taken together, the approaches and the recurrence episodes distinguish the process "
 "from the state it does or does not produce, and the distribution of episodes over delay "
 "distinguishes a led process from a reciprocal one. The two analyses are not redundant: the "
 "approaches separate trials A and B, in which ground has to be made up, from trials C and D, in "
 "which it does not, while the episodes separate trial C from trial D, in which the lead changes "
 "hands.")

doc.save(os.path.join(os.path.dirname(__file__), "..", "Results_illustrative_example.docx"))
print("written")
