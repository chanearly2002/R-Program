# 中文酒店评论的情感分类：基于R语言的程序设计与应用

《程序设计与应用》期末课程论文的全部交付物：论文、可运行的 R 脚本、数据与运行说明。

## 交付物一览

| 交付物 | 位置 |
|:--|:--|
| 论文（Word） | `论文_中文酒店评论的情感分类.docx` |
| 可运行的 R 脚本 | `run_all.R`（一键运行）、`code/00_functions.R` ~ `code/05_compare.R` |
| 数据 | `data/ChnSentiCorp_htl_all.csv` |
| 运行说明 | 本文件 |

其余文件：`R-Program.Rproj` 为 RStudio 项目文件；`paper/` 为论文的 Markdown 源稿与生成 docx 的脚本（复现分析不需要它们）；`output/` 为运行后自动生成的图表与日志（仓库中已附一份运行结果，重新运行会被覆盖）。

## 数据

- 名称：ChnSentiCorp_htl_all（携程酒店评论，7766 条，`label` 为 1 表示好评、0 表示差评，`review` 为评论原文）。
- 来源：GitHub 公开仓库 SophonPlus/ChineseNlpCorpus，原始下载链接
  <https://raw.githubusercontent.com/SophonPlus/ChineseNlpCorpus/master/datasets/ChnSentiCorp_htl_all/ChnSentiCorp_htl_all.csv>
- 仓库 `data/` 文件夹中已放好同一文件，无需另外下载。读取方式（UTF-8 编码）：

```r
raw <- read.csv("data/ChnSentiCorp_htl_all.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
```

## 运行环境与依赖程序包

- R 4.2 及以上版本（Windows 下 R 4.2 起默认使用 UTF-8，中文处理最稳妥）；开发时使用 R 4.3.3。
- 只用到 R 自带的 `base`、`stats`、`graphics`、`grDevices`、`utils`，以及随 R 一起安装的推荐包 `class`（只用于核对近邻分类结果）。**无需安装任何额外程序包。**

## 运行步骤

1. 下载或克隆整个仓库（保持目录结构不变）。
2. 双击 `R-Program.Rproj`，用 RStudio 打开项目。这样工作目录会自动设为项目根目录。
   - 若不使用项目文件，请先在控制台运行 `setwd("项目根目录的路径")`。
3. 打开 `run_all.R`，点击右上角 **Source**（或在控制台输入 `source("run_all.R")`）。
4. 等待运行完成（开发电脑上约 7 分钟，较慢的电脑可能需要 10 分钟以上，主要耗时在 Logistic 回归的梯度下降和循环版计时实验）。控制台最后会显示“全部运行完成”以及 `sessionInfo()`。

脚本运行顺序（`run_all.R` 已按此顺序调用，也可在同一个 R 会话中手动逐个运行）：

| 顺序 | 脚本 | 内容 | 约耗时 |
|:--|:--|:--|:--|
| 0 | `code/00_functions.R` | 全部自编函数（只定义，不计算） | <1 秒 |
| 1 | `code/01_toy_example.R` | 简单数值例子（论文 3.4 节） | <1 秒 |
| 2 | `code/02_data_prep.R` | 读数据、清洗、划分、TF-IDF 向量化；保存 `output/prep.RData` | 约 10 秒 |
| 3 | `code/03_knn.R` | 余弦近邻：检索示例、选 k、测试、循环与矩阵对比、与 `class::knn()` 核对 | 约 1.5 分钟 |
| 4 | `code/04_logistic.R` | 梯度下降 Logistic 回归：梯度实现对比、步长、惩罚系数、与 `optim()`/`glm()` 核对 | 约 4 分钟 |
| 5 | `code/05_compare.R` | 两种方法综合对比：测试集表现、训练样本量、失败情形 | 约 1.5 分钟 |

第 3～5 个脚本开头会检查所需对象是否已在内存中，若没有则自动读取前面脚本保存的 `.RData` 文件，因此在运行过第 2 个脚本后也可以单独运行它们（仍需先运行 `00_functions.R`）。

所有随机过程均已设置随机种子（数据划分 2026；其余实验 3031～3033、5051～5052），分类结果可完全复现。运行时间（论文表 4-5、表 4-6、表 4-8 中的“秒”）会随电脑而变化，这是正常现象。

## 主要输出

| 文件 | 论文中的位置 |
|:--|:--|
| `output/figures/fig1_data_overview.png` | 图 1 数据概况 |
| `output/figures/fig2_knn_k.png` | 图 2 邻居数的影响 |
| `output/figures/fig3_gd_step.png` | 图 3 不同步长的收敛过程 |
| `output/figures/fig4_lambda.png` | 图 4 惩罚系数的影响 |
| `output/figures/fig5_top_features.png` | 图 5 权重最大的好评/差评特征 |
| `output/figures/fig6_learning_curve.png` | 图 6 训练样本量的影响 |
| `output/tables/*.csv` | 论文各表的原始数值（UTF-8 编码，可用 RStudio 或记事本打开） |
| `output/run_log.txt` | 完整的控制台输出，可与论文数字逐一对照 |

## 常见问题

- **代码中的中文注释显示为乱码**：在 RStudio 中选择 *File → Reopen with Encoding… → UTF-8*。
- **图中中文显示为方框**：`code/00_functions.R` 末尾的 `open_png()` 会按操作系统选择中文字体（Windows 用微软雅黑，macOS 用苹方，Linux 用思源黑体）。如仍有问题，可把其中的字体名改成本机已安装的中文字体。
- **提示找不到数据文件**：说明工作目录不是项目根目录，见“运行步骤”第 2 步。
