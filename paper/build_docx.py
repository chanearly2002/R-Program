"""把论文各部分 Markdown 与附录代码合并，并用 pandoc 生成 docx。
用法（在项目根目录）：python3 paper/build_docx.py
需要：pandoc；paper/reference.docx（由 paper/make_reference_docx.py 生成的中文样式模板）。
"""
import pathlib
import subprocess

root = pathlib.Path(__file__).resolve().parent.parent
paper = root / "paper"
parts = ["part0_front.md", "part1_intro_method.md", "part2_results.md", "part3_conclusion.md"]
text = "\n\n".join((paper / p).read_text(encoding="utf-8") for p in parts)

code_files = [
    ("run_all.R", "B.1 一键运行脚本 run_all.R"),
    ("code/00_functions.R", "B.2 自编函数 code/00_functions.R"),
    ("code/01_toy_example.R", "B.3 简单数值例子 code/01_toy_example.R"),
    ("code/02_data_prep.R", "B.4 数据准备 code/02_data_prep.R"),
    ("code/03_knn.R", "B.5 余弦近邻分类 code/03_knn.R"),
    ("code/04_logistic.R", "B.6 梯度下降Logistic回归 code/04_logistic.R"),
    ("code/05_compare.R", "B.7 综合对比 code/05_compare.R"),
]
app = ["# 附录 B 完整代码", "",
       "以下代码与仓库中的源文件完全相同，按运行顺序排列。运行方法见附录 A。", ""]
for f, title in code_files:
    src = (root / f).read_text(encoding="utf-8").rstrip("\n")
    app += [f"## {title}", "", "```r", src, "```", ""]
text += "\n\n" + "\n".join(app)

full = paper / "_full.md"
full.write_text(text, encoding="utf-8")
out = root / "论文_中文酒店评论的情感分类.docx"
subprocess.run([
    "pandoc", str(full), "-o", str(out),
    "--from", "markdown+pipe_tables+tex_math_dollars+footnotes+implicit_figures",
    "--reference-doc", str(paper / "reference.docx"),
    "--resource-path", str(paper),
    "--no-highlight",
], check=True)
# 后处理：代码块字号 7.5pt；表格内文字 10pt、单倍行距
from docx import Document
from docx.shared import Pt
d = Document(str(out))
for para in d.paragraphs:
    if para.style is not None and para.style.name == "Source Code":
        for r in para.runs:
            r.font.size = Pt(7.5)
for tb in d.tables:
    for row in tb.rows:
        for cell in row.cells:
            for para in cell.paragraphs:
                para.paragraph_format.line_spacing = 1.15
                para.paragraph_format.first_line_indent = Pt(0)
                for r in para.runs:
                    r.font.size = Pt(10)
d.save(str(out))
print("written", out)
