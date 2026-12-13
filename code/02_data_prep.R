# =====================================================================
# 02_data_prep.R  数据读取、清洗、划分与TF-IDF向量化
# 输入：data/ChnSentiCorp_htl_all.csv
# 输出：output/prep.RData（供03至05脚本使用）、图1、表1
# =====================================================================

cat("\n========== 02 数据准备 ==========\n")                   # 在控制台标出当前步骤

# ---- 1. 读取数据 ----
raw <- read.csv(                                              # 读取酒店评论数据
  "data/ChnSentiCorp_htl_all.csv",                            # 数据文件位置
  fileEncoding = "UTF-8",                                     # 原文件为UTF-8编码
  stringsAsFactors = FALSE                                    # 评论保持字符型
)                                                             # 结束数据读取
cat("原始评论条数：", nrow(raw), "\n")                       # 显示原始规模
print(table(raw$label))                                       # 显示原始正负向条数

# ---- 2. 清洗：只保留汉字，删除过短与重复评论 ----
raw$text <- clean_text(raw$review)                            # 删除标点、数字和字母
raw$nchar <- nchar(raw$text)                                  # 计算清洗后的汉字个数
drop_short <- raw$nchar < 2                                   # 少于两个汉字无法形成二元组
drop_dup <- duplicated(raw$text) & !drop_short                # 清洗后文字完全相同的重复评论
cat("删除过短评论：", sum(drop_short), "条；删除重复评论：", sum(drop_dup), "条\n") # 报告删除条数
dat <- raw[!drop_short & !drop_dup, , drop = FALSE]           # 保留有效评论
rownames(dat) <- NULL                                         # 重新编排行号
dat$y <- ifelse(dat$label == 1, "pos", "neg")                 # 一表示好评，零表示差评
cat("有效评论条数：", nrow(dat), "\n")                       # 显示有效规模

# ---- 3. 分层随机划分：训练60%、验证20%、测试20% ----
set.seed(2026)                                                # 固定随机种子，保证划分可复现
dat$split <- ""                                               # 预留划分标记
for (lab in c("neg", "pos"))                                  # 正负两类分别抽样，保持类别比例
{                                                             # 开始处理当前类别
  id <- which(dat$y == lab)                                   # 找到当前类别的全部位置
  id <- id[sample.int(length(id))]                            # 随机打乱这些位置
  m <- length(id)                                             # 当前类别的评论数
  n_tr <- floor(0.6 * m)                                      # 训练集条数向下取整
  n_va <- floor(0.2 * m)                                      # 验证集条数向下取整
  dat$split[id[seq_len(n_tr)]] <- "train"                     # 前60%作为训练集
  dat$split[id[n_tr + seq_len(n_va)]] <- "valid"              # 接下来20%作为验证集
  dat$split[id[(n_tr + n_va + 1):m]] <- "test"                # 其余作为测试集
}                                                             # 结束当前类别
ir <- which(dat$split == "train")                             # 训练集位置
iv <- which(dat$split == "valid")                             # 验证集位置
it <- which(dat$split == "test")                              # 测试集位置
tab_split <- table(划分 = factor(dat$split, levels = c("train", "valid", "test")), # 固定划分的显示顺序
                   类别 = dat$y)                              # 按类别统计条数
print(tab_split)                                              # 显示各集合的类别构成

# ---- 4. 切分、建立词表与TF-IDF ----
t_prep <- system.time(                                        # 记录向量化总耗时
{                                                             # 开始计时代码块
  tok <- tokenize(dat$text)                                   # 每条评论切分为一元字和二元组
  vocab <- build_vocab(tok[ir], min_df = 3, max_feat = 2000)  # 只用训练集建立词表
  C_all <- count_matrix(tok, vocab$term)                      # 全部评论按同一词表计数
  idf <- idf_fit(C_all[ir, , drop = FALSE])                   # 只用训练集计算逆文档频率
  W <- tfidf_apply(C_all, idf)                                # 得到按行归一化的TF-IDF矩阵
}                                                             # 结束计时代码块
)[["elapsed"]]                                                # 提取实际耗时
n_feat_all <- length(unique(unlist(tok[ir])))                 # 训练集中出现过的全部特征数
zero_doc <- which(rowSums(W^2) == 0)                          # 不含任何词表特征的评论
cat("训练集不同特征总数：", n_feat_all, "；保留特征数：", ncol(W), "\n") # 报告特征规模
cat("最低文档频率：", min(vocab$df), "；零向量评论：", length(zero_doc), "条\n") # 报告截断位置
cat("矩阵规模：", nrow(W), "x", ncol(W), "；非零元素比例：",   # 报告稀疏程度
    round(mean(W > 0), 4), "；向量化耗时：", t_prep, "秒\n")  # 报告耗时
y_all <- dat$y                                                # 全部评论的类别
y01 <- ifelse(y_all == "pos", 1, 0)                           # 全部评论的零一标签

# ---- 5. 数据概况表与图1 ----
tab1 <- data.frame(                                           # 整理表1：数据集基本情况
  集合 = c("训练集", "验证集", "测试集", "合计"),             # 四行名称
  好评 = c(tab_split[, "pos"], sum(tab_split[, "pos"])),      # 各集合好评条数
  差评 = c(tab_split[, "neg"], sum(tab_split[, "neg"])),      # 各集合差评条数
  合计 = c(rowSums(tab_split), sum(tab_split))                # 各集合总条数
)                                                             # 结束表1
tab1$差评比例 <- round(tab1$差评 / tab1$合计, 4)              # 计算差评比例
print(tab1, row.names = FALSE)                                # 显示表1
write.csv(tab1, "output/tables/tab1_data_split.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存表1
len_tab <- aggregate(nchar ~ y, data = dat, FUN = function(v) # 按类别汇总评论长度
  c(均值 = mean(v), 中位数 = median(v), 最大值 = max(v)))     # 计算均值、中位数和最大值
print(len_tab)                                                # 显示长度统计

open_png("output/figures/fig1_data_overview.png", 8, 3.6)     # 打开图1
par(mfrow = c(1, 2))                                          # 一行两图
barplot(table(factor(dat$y, levels = c("pos", "neg"),         # 绘制类别条数柱状图
                     labels = c("好评", "差评"))),            # 使用中文类别名
        col = c("#2f6f9f", "#b45f3c"), ylab = "评论条数",     # 设置颜色和纵轴
        main = "(a) 类别分布")                                # 设置标题
hist(pmin(dat$nchar[dat$y == "pos"], 400), breaks = seq(0, 400, 20), # 好评长度分布（截至400字）
     col = adjustcolor("#2f6f9f", 0.5), border = "white",     # 半透明蓝色
     xlab = "清洗后汉字数（超过400按400计）", ylab = "评论条数", # 设置坐标轴
     main = "(b) 评论长度分布")                               # 设置标题
hist(pmin(dat$nchar[dat$y == "neg"], 400), breaks = seq(0, 400, 20), # 差评长度分布
     col = adjustcolor("#b45f3c", 0.5), border = "white", add = TRUE) # 叠加在同一图中
legend("topright", c("好评", "差评"), fill = adjustcolor(c("#2f6f9f", "#b45f3c"), 0.5), bty = "n") # 图例
dev.off()                                                     # 关闭图形设备

save(dat, ir, iv, it, tok, vocab, C_all, idf, W, y_all, y01,  # 保存后续脚本所需对象
     file = "output/prep.RData")                              # 保存位置
