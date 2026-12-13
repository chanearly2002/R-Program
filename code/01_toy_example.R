# =====================================================================
# 01_toy_example.R  简单数值例子：四条训练短评 + 一条查询
# 目的：用可以手算的小例子展示 切分 -> TF-IDF -> 余弦相似度 -> 近邻投票，
#       以及 Logistic 回归梯度下降第一步怎样改变特征权重。
# 运行前需要先运行 00_functions.R。
# =====================================================================

cat("\n========== 01 简单数值例子 ==========\n")              # 在控制台标出当前步骤

txt_toy <- c("房间干净", "房间很脏", "服务很好", "服务很差")  # 四条训练短评
y_toy <- c("pos", "neg", "pos", "neg")                       # 四条短评的已有标签
q_toy <- "房间很好"                                          # 一条待判断的新评论

# ---- 第一步：切分为一元字和二元组 ----
tok_toy <- tokenize(c(txt_toy, q_toy))                        # 对五条短句分别切分
names(tok_toy) <- c("A", "B", "C", "D", "q")                  # 用编号命名切分结果
print(sapply(tok_toy, paste, collapse = " "))                 # 显示每条短句的全部特征

# ---- 第二步：只用训练短评建立词表并计算文档频率 ----
voc_toy <- build_vocab(tok_toy[1:4], min_df = 1, max_feat = 100) # 词表只来自四条训练短评
C_toy <- count_matrix(tok_toy, voc_toy$term)                  # 五条短句的词频矩阵
rownames(C_toy) <- names(tok_toy)                             # 用编号命名各行
idf_toy <- idf_fit(C_toy[1:4, , drop = FALSE])                # 只用训练短评计算逆文档频率
toy_idf_tab <- data.frame(                                    # 整理词表、文档频率与逆文档频率
  特征 = voc_toy$term,                                        # 特征文字
  文档频率 = voc_toy$df,                                      # 出现该特征的训练短评数
  逆文档频率 = round(idf_toy, 4)                              # 平滑后的逆文档频率
)                                                             # 结束整理
print(toy_idf_tab, row.names = FALSE)                         # 显示词表

# ---- 第三步：TF-IDF向量与余弦相似度 ----
W_toy <- tfidf_apply(C_toy, idf_toy)                          # 计算并按行归一化TF-IDF
S_toy <- sim_mat(W_toy["q", , drop = FALSE],                  # 查询向量
                 W_toy[1:4, , drop = FALSE])                  # 四条训练短评的向量
S_tf <- sim_mat(C_toy["q", , drop = FALSE],                   # 不加权时的查询词频向量
                C_toy[1:4, , drop = FALSE])                   # 不加权时的训练词频向量
toy_sim_tab <- data.frame(                                    # 整理两种表示下的相似度
  编号 = c("A", "B", "C", "D"),                               # 训练短评编号
  评论 = txt_toy,                                             # 训练短评原文
  标签 = y_toy,                                               # 已有标签
  共有特征 = sapply(tok_toy[1:4], function(t)                 # 统计与查询共有的特征
    paste(intersect(t, tok_toy$q), collapse = " ")),          # 用空格连接共有特征
  词频余弦 = round(drop(S_tf), 4),                            # 只用词频时的余弦相似度
  TFIDF余弦 = round(drop(S_toy), 4)                           # 使用TF-IDF时的余弦相似度
)                                                             # 结束整理
print(toy_sim_tab, row.names = FALSE)                         # 显示相似度表

# ---- 第四步：近邻投票 ----
for (k in c(1, 3))                                            # 分别取一个和三个邻居
{                                                             # 开始当前邻居数
  pk <- vote_knn(S_toy, y_toy, k = k)                         # 用TF-IDF相似度投票
  cat("k =", k, "时预测：", pk, "\n")                         # 显示预测类别
}                                                             # 结束当前邻居数

# ---- 第五步：Logistic回归梯度下降的第一步 ----
X_toy <- add_intercept(W_toy[1:4, , drop = FALSE])            # 训练短评的设计矩阵
y01_toy <- ifelse(y_toy == "pos", 1, 0)                       # 正向记为1，负向记为0
b0 <- rep(0, ncol(X_toy))                                     # 全部参数从0出发
p0 <- sigmoid(drop(X_toy %*% b0))                             # 初始预测概率全为0.5
g0 <- logit_gr(b0, X_toy, y01_toy, lambda = 0)                # 计算初始梯度
b1 <- b0 - 1 * g0                                             # 步长取1，完成第一次更新
show_id <- c("(截距)", "干净", "很好", "很脏", "很差", "房间", "很") # 选出几个有代表性的参数
toy_gd_tab <- data.frame(                                     # 整理第一步更新
  参数 = show_id,                                             # 参数名称
  初始梯度 = round(g0[show_id], 4),                           # 初始梯度
  更新后取值 = round(b1[show_id], 4)                          # 一步更新后的参数
)                                                             # 结束整理
print(p0)                                                     # 显示初始概率
print(toy_gd_tab, row.names = FALSE)                          # 显示梯度与更新结果
q_score <- sum(c(1, W_toy["q", ]) * b1)                       # 查询评论在一步更新后的线性得分
cat("一步更新后查询的正向概率：", round(sigmoid(q_score), 4), "\n") # 显示查询的正向概率

write.csv(toy_idf_tab, "output/tables/toy_idf.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存词表
write.csv(toy_sim_tab, "output/tables/toy_similarity.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存相似度表
write.csv(toy_gd_tab, "output/tables/toy_gd_step.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存梯度表
