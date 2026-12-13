# =====================================================================
# 03_knn.R  余弦相似度近邻分类：检索、选k、测试、实现对比与结果核对
# 需要：00_functions.R 已运行；02_data_prep.R 已运行（或存在output/prep.RData）
# 输出：output/knn_result.RData、图2、表2至表5
# =====================================================================

cat("\n========== 03 近邻分类 ==========\n")                   # 在控制台标出当前步骤
if (!exists("W"))                                             # 若当前会话中没有向量矩阵
{                                                             # 开始读取保存的结果
  load("output/prep.RData")                                   # 读取02脚本保存的对象
}                                                             # 结束读取

Wr <- W[ir, , drop = FALSE]                                   # 训练集（参考集）向量
yr <- y_all[ir]                                               # 训练集标签，顺序与Wr一致

# ---- 1. 一次真实检索：为新评论寻找相似评论 ----
q_txt <- "房间很脏，服务员态度也很差，不会再来了。"           # 一条不在数据集中的新评论
q_vec <- tfidf_apply(count_matrix(tokenize(clean_text(q_txt)), vocab$term), idf) # 用同一词表和逆文档频率转换
S_q <- sim_mat(q_vec, Wr)                                     # 计算新评论与全部训练评论的相似度
iq <- order(S_q[1, ], decreasing = TRUE)[seq_len(5)]          # 找到最相似的五条
retr <- data.frame(                                           # 整理检索结果
  排名 = 1:5,                                                 # 相似度排名
  评论 = substr(dat$review[ir[iq]], 1, 60),                   # 先映射回完整数据行，再截取前60字
  相似度 = round(S_q[1, iq], 4),                              # 余弦相似度
  已有标签 = yr[iq]                                           # 近邻已有的标签
)                                                             # 结束整理
print(retr, row.names = FALSE)                                # 显示检索结果
write.csv(retr, "output/tables/tab2_retrieval.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存表2

# ---- 2. 在验证集上选择邻居数 ----
ks <- c(1, 3, 5, 7, 9, 15, 21, 31, 51)                        # 事先规定的候选邻居数
t_sv <- system.time(Sv <- sim_mat(W[iv, , drop = FALSE], Wr))[["elapsed"]] # 验证集到训练集的相似度
Pv <- knn_multi_k(Sv, yr, ks)                                 # 每条验证评论只排序一次，得到全部k的预测
knn_val <- t(apply(Pv, 2, function(p) eval_cls(y_all[iv], p))) # 计算每个k的验证指标
knn_val <- data.frame(k = ks, round(knn_val, 4))              # 整理为数据框
print(knn_val, row.names = FALSE)                             # 显示验证结果
best_k <- ks[which.max(knn_val$bal_acc)]                      # 事先规定：按平衡准确率选择，并列取较小k
cat("验证集选出的邻居数：", best_k, "\n")                     # 显示所选邻居数
write.csv(knn_val, "output/tables/tab3_knn_valid.csv", row.names = FALSE) # 保存表3

open_png("output/figures/fig2_knn_k.png", 7, 4)               # 打开图2
plot(ks, knn_val$accuracy, type = "b", pch = 19, col = "#2f6f9f", # 绘制准确率曲线
     ylim = range(0.5, 0.9, knn_val[, -1], na.rm = TRUE), log = "x", # 横轴取对数
     xlab = "邻居数 k（对数刻度）", ylab = "验证集指标",       # 坐标轴名称
     main = "邻居数对近邻分类的影响（验证集）")               # 图标题
lines(ks, knn_val$bal_acc, type = "b", pch = 17, col = "#b45f3c") # 平衡准确率曲线
lines(ks, knn_val$neg_recall, type = "b", pch = 15, col = "#6a8f3c") # 差评召回率曲线
abline(v = best_k, lty = 2, col = "grey40")                   # 标出所选k
legend("bottomright", c("准确率", "平衡准确率", "差评召回率"), # 图例
       col = c("#2f6f9f", "#b45f3c", "#6a8f3c"), pch = c(19, 17, 15), lty = 1, bty = "n")
dev.off()                                                     # 关闭图形设备

# ---- 3. 测试集：只在最后使用一次 ----
St <- sim_mat(W[it, , drop = FALSE], Wr)                      # 测试集到训练集的相似度
pred_knn <- vote_knn(St, yr, k = best_k)                      # 用选定的k预测测试集
cm_knn <- table(实际 = factor(y_all[it], levels = c("neg", "pos")), # 混淆矩阵的行：实际类别
                预测 = factor(pred_knn, levels = c("neg", "pos"))) # 混淆矩阵的列：预测类别
print(cm_knn)                                                 # 显示混淆矩阵
met_knn <- eval_cls(y_all[it], pred_knn)                      # 计算测试指标
print(round(met_knn, 4))                                      # 显示测试指标
maj <- names(which.max(table(yr)))                            # 训练集多数类别
met_base <- eval_cls(y_all[it], rep(maj, length(it)))         # 始终预测多数类别的基线
print(round(met_base, 4))                                     # 显示基线指标

# ---- 4. 对比一：循环与矩阵乘法 ----
set.seed(3031)                                                # 固定抽取查询的随机种子
q_pool <- sample(it, 100)                                     # 从测试集随机取100条作为计时查询
time_tab <- NULL                                              # 预留计时结果表
for (m in c(20, 50, 100))                                     # 三种查询规模
{                                                             # 开始当前规模
  Qm <- W[q_pool[seq_len(m)], , drop = FALSE]                 # 取前m条查询
  t_loop <- system.time(S_l <- sim_loop(Qm, Wr))[["elapsed"]] # 循环版耗时
  t_mat <- system.time(S_m <- sim_mat(Qm, Wr))[["elapsed"]]   # 矩阵版耗时
  same <- mean(vote_knn(S_l, yr, best_k) == vote_knn(S_m, yr, best_k)) # 两种实现的预测一致率
  time_tab <- rbind(time_tab, data.frame(                     # 追加本规模结果
    查询条数 = m,                                             # 查询数
    参考条数 = nrow(Wr),                                      # 参考数
    循环秒 = t_loop,                                          # 循环耗时
    矩阵秒 = t_mat,                                           # 矩阵耗时
    最大绝对差 = max(abs(S_l - S_m)),                         # 两种相似度的最大差
    预测一致率 = same                                         # 预测一致率
  ))                                                          # 结束追加
}                                                             # 结束当前规模
print(time_tab, row.names = FALSE)                            # 显示计时结果
write.csv(time_tab, "output/tables/tab4_sim_timing.csv", row.names = FALSE) # 保存表4

# ---- 5. 对比二：自编程序与 class::knn() 的结果核对 ----
library(class)                                                # 加载R自带的推荐包class
set.seed(3032)                                                # 固定核对样本
ic <- sample(it, 200)                                         # 随机抽200条测试评论用于核对
Qc <- W[ic, , drop = FALSE]                                   # 核对用的查询向量
S_c <- sim_mat(Qc, Wr)                                        # 自编余弦相似度
p_self <- vote_knn(S_c, yr, best_k)                           # 自编余弦近邻预测
D_c <- outer(rowSums(Qc^2), rowSums(Wr^2), "+") -             # 按第四周公式计算平方欧氏距离
  2 * tcrossprod(Qc, Wr)                                      # 减去两倍内积
p_euc <- character(nrow(D_c))                                 # 预留欧氏距离版本的预测
for (i in seq_len(nrow(D_c)))                                 # 依次处理每条核对评论
{                                                             # 开始第i条
  id <- order(D_c[i, ])[seq_len(best_k)]                      # 距离最小的k个位置
  cnt <- table(factor(yr[id], levels = c("neg", "pos")))      # 统计票数
  p_euc[i] <- c("neg", "pos")[which.max(cnt)]                 # 多数票类别
}                                                             # 结束第i条
set.seed(3033)                                                # class::knn()在并列时随机决定，固定种子
t_cls <- system.time(                                         # 记录成熟函数耗时
  p_pkg <- as.character(knn(Wr, Qc, factor(yr), k = best_k))  # 调用class::knn()，使用全部训练评论
)[["elapsed"]]                                                # 提取耗时
z_tr <- which(rowSums(Wr^2) == 0)                             # 训练集中的零向量评论
cat("训练集零向量评论：", dat$review[ir[z_tr]], "（标签：", yr[z_tr], "）\n") # 显示该评论原文
cat("它到每条查询的平方欧氏距离均为：", unique(round(D_c[, z_tr], 6)), "\n") # 单位向量到零向量的距离
cat("真实近邻中最小平方距离的中位数：", round(median(apply(D_c[, -z_tr], 1, min)), 4), "\n") # 对比
nz <- setdiff(seq_len(nrow(Wr)), z_tr)                        # 非零向量的训练评论位置
set.seed(3033)                                                # 再次固定随机种子
p_pkg2 <- as.character(knn(Wr[nz, , drop = FALSE], Qc,        # 剔除零向量后再调用class::knn()
                           factor(yr[nz]), k = best_k))       # 使用相同的邻居数
chk_tab <- data.frame(                                        # 整理核对结果
  比较 = c("自编余弦 vs 自编欧氏距离（含零向量）",            # 第一组比较
          "自编欧氏距离 vs class::knn()（含零向量）",          # 第二组比较
          "自编余弦 vs class::knn()（含零向量）",              # 第三组比较
          "自编余弦 vs class::knn()（剔除零向量）"),           # 第四组比较
  一致率 = c(mean(p_self == p_euc), mean(p_euc == p_pkg),     # 前两组一致率
          mean(p_self == p_pkg), mean(p_self == p_pkg2)),     # 后两组一致率
  不一致条数 = c(sum(p_self != p_euc), sum(p_euc != p_pkg),   # 前两组不一致条数
            sum(p_self != p_pkg), sum(p_self != p_pkg2))      # 后两组不一致条数
)                                                             # 结束整理
print(chk_tab, row.names = FALSE)                             # 显示核对结果
cat("class::knn()耗时：", t_cls, "秒\n")                      # 显示成熟函数耗时
write.csv(chk_tab, "output/tables/tab5_knn_check.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存表5

save(retr, knn_val, best_k, pred_knn, cm_knn, met_knn, met_base, time_tab, chk_tab, # 保存后续需要的结果
     t_cls, St, file = "output/knn_result.RData")             # 保存位置
