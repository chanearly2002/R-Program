# =====================================================================
# 05_compare.R  两种方法的综合对比：测试集表现、训练规模、失败情形
# 需要：00_functions.R 已运行；02至04脚本已运行（或存在对应的.RData文件）
# 输出：图6、表10至表12
# =====================================================================

cat("\n========== 05 综合对比 ==========\n")                   # 在控制台标出当前步骤
if (!exists("W"))                                             # 若当前会话中没有向量矩阵
{                                                             # 开始读取
  load("output/prep.RData")                                   # 读取02脚本的结果
}                                                             # 结束读取
if (!exists("pred_knn"))                                      # 若没有近邻分类结果
{                                                             # 开始读取
  load("output/knn_result.RData")                             # 读取03脚本的结果
}                                                             # 结束读取
if (!exists("fit_lr"))                                        # 若没有Logistic回归结果
{                                                             # 开始读取
  load("output/logit_result.RData")                           # 读取04脚本的结果
}                                                             # 结束读取

# ---- 1. 测试集上的整体比较 ----
cmp_tab <- rbind(                                             # 合并各方法的测试指标
  始终预测好评 = met_base,                                    # 多数类基线
  余弦近邻 = met_knn,                                         # 自编近邻分类
  Logistic梯度下降 = met_lr,                                  # 自编梯度下降Logistic回归
  Logistic完全收敛BFGS = met_bf                               # 成熟优化器得到的完全收敛解
)                                                             # 结束合并
cmp_tab <- data.frame(方法 = rownames(cmp_tab), round(cmp_tab, 4), row.names = NULL) # 整理为数据框
print(cmp_tab, row.names = FALSE)                             # 显示比较表
write.csv(cmp_tab, "output/tables/tab10_test_compare.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存表10
agree <- table(近邻 = pred_knn, Logistic = pred_lr)           # 两种方法预测的交叉表
print(agree)                                                  # 显示交叉表
cat("两种方法预测一致率：", round(mean(pred_knn == pred_lr), 4), "\n") # 显示一致率

# ---- 2. 适用条件：训练样本量变化后的表现（在验证集上评价） ----
sizes <- c(300, 600, 1200, 2400)                              # 训练子样本的规模
lc_tab <- NULL                                                # 预留学习曲线结果
set.seed(5051)                                                # 固定子样本抽取
for (m in sizes)                                              # 依次处理每个训练规模
{                                                             # 开始当前规模
  sub <- NULL                                                 # 预留子样本位置
  for (lab in c("neg", "pos"))                                # 两类分别按原比例抽取
  {                                                           # 开始当前类别
    pool <- ir[y_all[ir] == lab]                              # 训练集中该类别的位置
    m_lab <- round(m * length(pool) / length(ir))             # 该类别应抽取的条数
    sub <- c(sub, pool[sample.int(length(pool), m_lab)])      # 无放回抽取
  }                                                           # 结束当前类别
  voc_s <- build_vocab(tok[sub], min_df = 3, max_feat = 2000) # 只用子样本建立词表
  C_s <- count_matrix(tok, voc_s$term)                        # 全部评论按子样本词表计数
  idf_s <- idf_fit(C_s[sub, , drop = FALSE])                  # 只用子样本计算逆文档频率
  W_s <- tfidf_apply(C_s, idf_s)                              # 得到TF-IDF矩阵
  S_s <- sim_mat(W_s[iv, , drop = FALSE], W_s[sub, , drop = FALSE]) # 验证集到子样本的相似度
  p_k <- vote_knn(S_s, y_all[sub], k = best_k)                # 近邻分类预测
  X_s <- add_intercept(W_s)                                   # 设计矩阵
  f_s <- gd(logit_fn, logit_gr, rep(0, ncol(X_s)), step = step_use, # 梯度下降拟合
            tol = 1e-4, max_it = 3000,                        # 与正式模型相同的阈值
            X = X_s[sub, , drop = FALSE], y = y01[sub], lambda = best_lam) # 子样本与选定惩罚系数
  p_l <- ifelse(drop(X_s[iv, , drop = FALSE] %*% f_s$par) > 0, "pos", "neg") # Logistic预测
  lc_tab <- rbind(lc_tab, data.frame(                         # 追加当前规模结果
    训练条数 = length(sub), 特征数 = ncol(W_s),               # 规模信息
    近邻_准确率 = eval_cls(y_all[iv], p_k)[["accuracy"]],     # 近邻准确率
    近邻_平衡准确率 = eval_cls(y_all[iv], p_k)[["bal_acc"]],  # 近邻平衡准确率
    Logistic_准确率 = eval_cls(y_all[iv], p_l)[["accuracy"]], # Logistic准确率
    Logistic_平衡准确率 = eval_cls(y_all[iv], p_l)[["bal_acc"]], # Logistic平衡准确率
    Logistic_迭代次数 = f_s$iter                              # 梯度下降迭代次数
  ))                                                          # 结束追加
}                                                             # 结束当前规模
p_full_k <- knn_val$bal_acc[knn_val$k == best_k]              # 全部训练集时的近邻平衡准确率
lc_tab <- rbind(lc_tab, data.frame(                           # 追加全部训练集的结果（来自03、04脚本）
  训练条数 = length(ir), 特征数 = ncol(W),                    # 全部训练集规模
  近邻_准确率 = knn_val$accuracy[knn_val$k == best_k],        # 近邻准确率
  近邻_平衡准确率 = p_full_k,                                 # 近邻平衡准确率
  Logistic_准确率 = lam_tab$accuracy[lam_tab$lambda == best_lam], # Logistic准确率
  Logistic_平衡准确率 = lam_tab$bal_acc[lam_tab$lambda == best_lam], # Logistic平衡准确率
  Logistic_迭代次数 = fit_lr$iter                             # 迭代次数（热启动）
))                                                            # 结束追加
lc_tab[, 3:6] <- round(lc_tab[, 3:6], 4)                      # 保留四位小数
print(lc_tab, row.names = FALSE)                              # 显示学习曲线结果
write.csv(lc_tab, "output/tables/tab11_learning_curve.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存表11

open_png("output/figures/fig6_learning_curve.png", 7, 4)      # 打开图6
plot(lc_tab$训练条数, lc_tab$Logistic_平衡准确率, type = "b", pch = 19, # Logistic曲线
     col = "#2f6f9f", log = "x", ylim = c(0.5, 0.9),          # 横轴取对数
     xlab = "训练评论条数（对数刻度）", ylab = "验证集平衡准确率", # 坐标轴
     main = "训练样本量对两种方法的影响")                     # 标题
lines(lc_tab$训练条数, lc_tab$近邻_平衡准确率, type = "b", pch = 17, col = "#b45f3c") # 近邻曲线
legend("bottomright", c("Logistic回归（梯度下降）", "余弦近邻"), # 图例
       col = c("#2f6f9f", "#b45f3c"), pch = c(19, 17), lty = 1, bty = "n")
dev.off()                                                     # 关闭图形设备

# ---- 3. 失败情形：哪些评论更容易判错 ----
txt_t <- dat$text[it]                                         # 测试集清洗后文本
turn <- grepl("但|不过|可是|然而|就是|只是", txt_t)           # 是否含转折或让步词
len_g <- cut(dat$nchar[it], c(0, 30, 100, Inf),               # 按清洗后汉字数分为三组
             labels = c("短（≤30字）", "中（31-100字）", "长（>100字）")) # 分组名称
err_k <- pred_knn != y_all[it]                                # 近邻分类是否出错
err_l <- pred_lr != y_all[it]                                 # Logistic回归是否出错
grp_err <- function(g)                                        # 定义按组、按实际类别计算错误率的函数
{                                                             # 开始函数主体
  neg <- y_all[it] == "neg"                                   # 实际为差评的位置
  data.frame(                                                 # 返回数据框
    组别 = levels(factor(g)),                                 # 组名
    差评条数 = as.integer(tapply(neg, g, sum)),               # 每组实际差评条数
    差评漏判率_近邻 = round(tapply(err_k[neg], g[neg], mean), 4), # 差评被判为好评的比例
    差评漏判率_Logistic = round(tapply(err_l[neg], g[neg], mean), 4), # 同上，Logistic回归
    好评条数 = as.integer(tapply(!neg, g, sum)),              # 每组实际好评条数
    好评误判率_近邻 = round(tapply(err_k[!neg], g[!neg], mean), 4), # 好评被判为差评的比例
    好评误判率_Logistic = round(tapply(err_l[!neg], g[!neg], mean), 4), # 同上，Logistic回归
    row.names = NULL                                          # 不保留行名
  )                                                           # 结束数据框
}                                                             # 结束函数
fail_tab <- rbind(                                            # 合并两种分组
  grp_err(factor(ifelse(turn, "含转折词", "不含转折词"),      # 按是否含转折词分组
                 levels = c("含转折词", "不含转折词"))),      # 固定组的顺序
  grp_err(len_g)                                              # 按长度分组
)                                                             # 结束合并
print(fail_tab, row.names = FALSE)                            # 显示失败情形分析
write.csv(fail_tab, "output/tables/tab12_failure.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存表12

both_wrong <- which(err_k & err_l)                            # 两种方法都判错的测试评论
cat("两种方法都判错的条数：", length(both_wrong), "\n")       # 显示条数
set.seed(5052)                                                # 固定抽取的错误案例
ex <- both_wrong[sample.int(length(both_wrong), 6)]           # 随机抽取6条阅读
err_case <- data.frame(                                       # 整理错误案例
  评论 = substr(dat$review[it[ex]], 1, 80),                   # 原评论前80字
  实际 = y_all[it[ex]],                                       # 实际标签
  Logistic正向概率 = round(prob_lr[ex], 3)                    # Logistic给出的正向概率
)                                                             # 结束整理
print(err_case, row.names = FALSE)                            # 显示错误案例
write.csv(err_case, "output/tables/tab12b_error_cases.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存错误案例
