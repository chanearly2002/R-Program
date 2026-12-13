"""Customize pandoc's reference.docx for a Chinese course paper."""
import sys
from docx import Document
from docx.shared import Pt, Cm, RGBColor
from docx.enum.text import WD_ALIGN_PARAGRAPH, WD_LINE_SPACING
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

src, dst = sys.argv[1], sys.argv[2]
doc = Document(src)


def set_fonts(style, east, west, size=None, bold=None, color_black=True, italic=False):
    f = style.font
    f.name = west
    if size is not None:
        f.size = Pt(size)
    if bold is not None:
        f.bold = bold
    f.italic = italic
    if color_black:
        f.color.rgb = RGBColor(0, 0, 0)
    rpr = style.element.get_or_add_rPr()
    rfonts = rpr.find(qn("w:rFonts"))
    if rfonts is None:
        rfonts = OxmlElement("w:rFonts")
        rpr.insert(0, rfonts)
    for a in ("w:ascii", "w:hAnsi", "w:cs"):
        rfonts.set(qn(a), west)
    rfonts.set(qn("w:eastAsia"), east)
    for a in ("w:asciiTheme", "w:hAnsiTheme", "w:eastAsiaTheme", "w:cstheme"):
        if rfonts.get(qn(a)) is not None:
            del rfonts.attrib[qn(a)]


def para(style, first_indent=None, align=None, before=0, after=0, line=1.5, keep=False):
    pf = style.paragraph_format
    if first_indent is not None:
        pf.first_line_indent = first_indent
    if align is not None:
        pf.alignment = align
    pf.space_before = Pt(before)
    pf.space_after = Pt(after)
    if line is not None:
        pf.line_spacing = line
    if keep:
        pf.keep_with_next = True


_all = {s.name: s for s in doc.styles}
names = list(_all)
class _S(dict):
    def __getitem__(self, k): return _all[k]
styles = _S()

for nm in ["Normal", "Body Text", "First Paragraph", "Compact"]:
    if nm in names:
        set_fonts(styles[nm], "宋体", "Times New Roman", 12)
for nm in ["Body Text", "First Paragraph"]:
    para(styles[nm], first_indent=Pt(24), align=WD_ALIGN_PARAGRAPH.JUSTIFY, before=0, after=0, line=1.5)
para(styles["Compact"], before=0, after=0, line=1.5)
para(styles["Normal"], before=0, after=0, line=1.5)

heads = {"Heading 1": 15, "Heading 2": 14, "Heading 3": 12, "Heading 4": 12}
for nm, sz in heads.items():
    if nm in names:
        set_fonts(styles[nm], "黑体", "Times New Roman", sz, bold=True)
        para(styles[nm], first_indent=Pt(0), before=12, after=6, line=1.3, keep=True)
para(styles["Heading 1"], align=WD_ALIGN_PARAGRAPH.CENTER, before=18, after=12, line=1.3, keep=True)

if "Title" in names:
    set_fonts(styles["Title"], "黑体", "Times New Roman", 18, bold=True)
    para(styles["Title"], first_indent=Pt(0), align=WD_ALIGN_PARAGRAPH.CENTER, before=24, after=12, line=1.3)
    # remove bottom border that pandoc's Title may carry
    ppr = styles["Title"].element.get_or_add_pPr()
    for b in ppr.findall(qn("w:pBdr")):
        ppr.remove(b)
for nm in ["Subtitle", "Author", "Date"]:
    if nm in names:
        set_fonts(styles[nm], "楷体", "Times New Roman", 12, bold=False)
        para(styles[nm], first_indent=Pt(0), align=WD_ALIGN_PARAGRAPH.CENTER, before=0, after=4, line=1.3)
if "Abstract" in names:
    set_fonts(styles["Abstract"], "宋体", "Times New Roman", 10.5)
    para(styles["Abstract"], first_indent=Pt(21), align=WD_ALIGN_PARAGRAPH.JUSTIFY, before=0, after=0, line=1.5)

if "Source Code" not in names:
    from docx.enum.style import WD_STYLE_TYPE
    _sc = doc.styles.add_style("Source Code", WD_STYLE_TYPE.PARAGRAPH)
    _sc.base_style = _all["Normal"]
    _all["Source Code"] = _sc
    names.append("Source Code")
if "Source Code" in names:
    set_fonts(styles["Source Code"], "宋体", "Consolas", 7.5, color_black=True)
if "Verbatim Char" in names:
    set_fonts(styles["Verbatim Char"], "宋体", "Consolas", 10, color_black=True)
if "Source Code" in names:
    para(styles["Source Code"], first_indent=Pt(0), align=WD_ALIGN_PARAGRAPH.LEFT, before=3, after=3, line=1.0)
    # light grey shading for code blocks
    ppr = styles["Source Code"].element.get_or_add_pPr()
    shd = OxmlElement("w:shd")
    shd.set(qn("w:val"), "clear")
    shd.set(qn("w:color"), "auto")
    shd.set(qn("w:fill"), "F4F4F4")
    ppr.append(shd)

for nm in ["Table Caption", "Image Caption", "Caption"]:
    if nm in names:
        set_fonts(styles[nm], "黑体", "Times New Roman", 10.5, bold=False, italic=False)
        para(styles[nm], first_indent=Pt(0), align=WD_ALIGN_PARAGRAPH.CENTER, before=6, after=6, line=1.2)
if "Captioned Figure" in names:
    para(styles["Captioned Figure"], first_indent=Pt(0), align=WD_ALIGN_PARAGRAPH.CENTER)
if "Figure" in names:
    para(styles["Figure"], first_indent=Pt(0), align=WD_ALIGN_PARAGRAPH.CENTER)

if "Block Text" in names:
    set_fonts(styles["Block Text"], "楷体", "Times New Roman", 11)
    para(styles["Block Text"], first_indent=Pt(0), before=4, after=4, line=1.4)

# page setup: A4
for s in doc.sections:
    s.page_width = Cm(21.0)
    s.page_height = Cm(29.7)
    s.top_margin = Cm(2.5)
    s.bottom_margin = Cm(2.3)
    s.left_margin = Cm(2.4)
    s.right_margin = Cm(2.4)

doc.save(dst)
print("saved", dst, len(names), "styles")
