# =====================================================================
# 04_logistic.R  梯度下降Logistic回归：实现对比、步长、惩罚系数、结果核对
# 需要：00_functions.R 已运行；02_data_prep.R 已运行（或存在output/prep.RData）
# 输出：output/logit_result.RData、图3至图5、表6至表9
# =====================================================================

cat("\n========== 04 Logistic回归 ==========\n")               # 在控制台标出当前步骤
if (!exists("W"))                                             # 若当前会话中没有向量矩阵
{                                                             # 开始读取保存的结果
  load("output/prep.RData")                                   # 读取02脚本保存的对象
}                                                             # 结束读取

X_all <- add_intercept(W)                                     # 全部评论的设计矩阵，第一列为截距
Xr <- X_all[ir, , drop = FALSE]                               # 训练集设计矩阵
yr01 <- y01[ir]                                               # 训练集零一标签
b_zero <- rep(0, ncol(X_all))                                 # 全部参数从0出发
names(b_zero) <- colnames(X_all)                              # 参数名与特征名一致

# ---- 1. 对比一：逐条累加的梯度与矩阵形式的梯度 ----
t_gl <- system.time(g_loop <- logit_gr_loop(b_zero, Xr, yr01, 1e-4))[["elapsed"]] # 循环版耗时
t_gv <- system.time(                                          # 矩阵版运行速度很快，重复20次再平均
  for (r in 1:20)                                             # 重复20次
  {                                                           # 开始一次计算
    g_vec <- logit_gr(b_zero, Xr, yr01, 1e-4)                 # 矩阵版梯度
  }                                                           # 结束一次计算
)[["elapsed"]] / 20                                           # 求平均耗时
grad_tab <- data.frame(                                       # 整理梯度计算对比
  方法 = c("逐条评论循环累加", "矩阵乘法"),                   # 两种实现
  单次耗时秒 = c(t_gl, t_gv),                                 # 单次耗时
  相对循环耗时 = c(1, t_gv / t_gl),                           # 相对耗时
  与循环版最大绝对差 = c(0, max(abs(g_loop - g_vec)))         # 数值差异
)                                                             # 结束整理
print(grad_tab, row.names = FALSE)                            # 显示对比结果

# ---- 2. 参数影响一：步长 ----
L_bound <- eigen(crossprod(Xr) / nrow(Xr), symmetric = TRUE,  # 计算X'X/n的最大特征值
                 only.values = TRUE)$values[1] / 4 + 1e-4     # 得到梯度变化速度的上界L
cat("梯度的利普希茨常数上界 L =", round(L_bound, 4),          # 报告理论上界
    "；理论保证收敛的步长上限 2/L =", round(2 / L_bound, 2), "\n") # 报告步长上限
steps <- c(1, 4, 8, 16, 32)                                   # 候选步长
step_fit <- list()                                            # 保存每个步长的结果
for (s in steps)                                              # 依次尝试每个步长
{                                                             # 开始当前步长
  step_fit[[as.character(s)]] <- gd(logit_fn, logit_gr, b_zero, # 调用课程优化器
                                    step = s, tol = 1e-4, max_it = 300, # 统一只运行300轮
                                    X = Xr, y = yr01, lambda = 1e-4) # 训练数据与惩罚系数
}                                                             # 结束当前步长
step_tab <- data.frame(                                       # 整理步长比较
  步长 = steps,                                               # 步长
  第10轮目标值 = sapply(step_fit, function(f) f$trace$value[11]), # 第10轮的目标函数值
  第300轮目标值 = sapply(step_fit, function(f) f$value),      # 第300轮的目标函数值
  上升次数 = sapply(step_fit, function(f) sum(diff(f$trace$value) > 0)), # 目标函数上升的轮数
  最终梯度 = sapply(step_fit, function(f) f$grad_max)         # 第300轮的梯度最大绝对值
)                                                             # 结束整理
print(step_tab, row.names = FALSE)                            # 显示步长比较
step_use <- max(steps[step_tab$上升次数 == 0])                # 选择目标函数始终下降的最大步长
cat("后续使用的步长：", step_use, "\n")                       # 显示所选步长

open_png("output/figures/fig3_gd_step.png", 7, 4.2)           # 打开图3
cols <- c("#999999", "#6a8f3c", "#2f6f9f", "#d08c2f", "#b45f3c") # 五种步长的颜色
plot(NA, xlim = c(0, 300), ylim = c(0.25, 1.2),               # 建立空白坐标系
     xlab = "迭代次数", ylab = "目标函数值（平均负对数似然+惩罚）", # 坐标轴名称
     main = "不同步长下梯度下降的收敛过程（λ = 1e-4）")        # 图标题
for (j in seq_along(steps))                                   # 依次画出每个步长
{                                                             # 开始当前步长
  tr <- step_fit[[j]]$trace                                   # 取出迭代轨迹
  lines(tr$iter, pmin(tr$value, 1.2), col = cols[j],         # 画目标函数曲线，过大值截断显示
        lwd = ifelse(steps[j] > step_use, 1, 2.2))            # 振荡的曲线画细一些，减少遮挡
}                                                             # 结束当前步长
legend("topright", paste("步长 =", steps), col = cols, lwd = 2, bty = "n") # 图例
dev.off()                                                     # 关闭图形设备

# ---- 3. 参数影响二：惩罚系数（热启动路径） ----
lambdas <- c(1e-2, 3e-3, 1e-3, 3e-4, 1e-4, 3e-5)              # 由大到小的候选惩罚系数
lam_fit <- list()                                             # 保存每个惩罚系数的结果
lam_tab <- NULL                                               # 预留比较表
b_cur <- b_zero                                               # 第一个惩罚系数从0出发
for (lam in lambdas)                                          # 依次处理每个惩罚系数
{                                                             # 开始当前惩罚系数
  tt <- system.time(                                          # 记录拟合耗时
    f <- gd(logit_fn, logit_gr, b_cur, step = step_use,       # 从上一个解出发（热启动）
            tol = 1e-4, max_it = 5000,                        # 梯度阈值与迭代上限
            X = Xr, y = yr01, lambda = lam)                   # 训练数据与惩罚系数
  )[["elapsed"]]                                              # 提取耗时
  b_cur <- f$par                                              # 保存解，作为下一个系数的起点
  lam_fit[[as.character(lam)]] <- f                           # 保存完整结果
  pv <- ifelse(drop(X_all[iv, ] %*% f$par) > 0, "pos", "neg") # 线性得分大于0即概率大于0.5
  lam_tab <- rbind(lam_tab, data.frame(                       # 追加当前结果
    lambda = lam, 迭代次数 = f$iter, 状态 = f$message,        # 惩罚系数、迭代次数和状态
    耗时秒 = round(tt, 1), 训练目标值 = round(f$value, 4),    # 耗时与目标函数值
    t(round(eval_cls(y_all[iv], pv), 4))                      # 验证集指标
  ))                                                          # 结束追加
}                                                             # 结束当前惩罚系数
print(lam_tab, row.names = FALSE)                             # 显示惩罚系数比较
best_lam <- lam_tab$lambda[which.max(lam_tab$bal_acc)]        # 事先规定：按验证集平衡准确率选择
cat("验证集选出的惩罚系数：", best_lam, "\n")                 # 显示所选惩罚系数
fit_lr <- lam_fit[[as.character(best_lam)]]                   # 取出最终模型
write.csv(lam_tab, "output/tables/tab7_lambda_valid.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存表7

open_png("output/figures/fig4_lambda.png", 7, 4)              # 打开图4
plot(lambdas, lam_tab$accuracy, log = "x", type = "b", pch = 19, # 准确率曲线
     col = "#2f6f9f", ylim = c(0, 1), xlab = "惩罚系数 λ（对数刻度）", # 坐标轴
     ylab = "验证集指标", main = "惩罚系数对Logistic回归的影响（验证集）") # 标题
lines(lambdas, lam_tab$bal_acc, type = "b", pch = 17, col = "#b45f3c") # 平衡准确率曲线
lines(lambdas, lam_tab$neg_recall, type = "b", pch = 15, col = "#6a8f3c") # 差评召回率曲线
abline(v = best_lam, lty = 2, col = "grey40")                 # 标出所选惩罚系数
legend("bottomleft", c("准确率", "平衡准确率", "差评召回率"),  # 图例
       col = c("#2f6f9f", "#b45f3c", "#6a8f3c"), pch = c(19, 17, 15), lty = 1, bty = "n")
dev.off()                                                     # 关闭图形设备

# ---- 4. 结果核对一：与 stats::optim() 的BFGS算法比较（相同目标函数） ----
t_opt <- system.time(                                         # 记录成熟优化器耗时
  f_opt <- optim(b_zero, logit_fn, logit_gr, method = "BFGS", # 使用拟牛顿法BFGS
                 control = list(maxit = 2000, reltol = 1e-12), # 放宽迭代上限、收紧收敛标准
                 X = Xr, y = yr01, lambda = best_lam)         # 与自编程序相同的数据和惩罚
)[["elapsed"]]                                                # 提取耗时
p_gd <- ifelse(drop(X_all[iv, ] %*% fit_lr$par) > 0, "pos", "neg")  # 自编梯度下降的验证集预测
p_bf <- ifelse(drop(X_all[iv, ] %*% f_opt$par) > 0, "pos", "neg")   # optim的验证集预测
opt_tab <- data.frame(                                        # 整理核对结果
  方法 = c("自编梯度下降", "stats::optim(BFGS)"),             # 两种方法
  目标函数值 = c(fit_lr$value, f_opt$value),                  # 目标函数值
  梯度最大绝对值 = c(fit_lr$grad_max,                         # 自编结果的梯度
                     max(abs(logit_gr(f_opt$par, Xr, yr01, best_lam)))), # optim结果的梯度
  迭代或函数调用次数 = c(fit_lr$iter, f_opt$counts[["function"]]), # 计算量
  耗时秒 = c(lam_tab$耗时秒[lam_tab$lambda == best_lam], round(t_opt, 1)) # 耗时
)                                                             # 结束整理
print(opt_tab, row.names = FALSE)                             # 显示核对结果
cat("两组系数最大绝对差：", signif(max(abs(fit_lr$par - f_opt$par)), 3), # 系数差异
    "；验证集预测一致率：", mean(p_gd == p_bf), "\n")          # 预测一致率

# ---- 5. 结果核对二：小模型上与 stats::glm() 比较（不加惩罚） ----
feat <- colnames(X_all)[-1]                                   # 全部特征名称（按文档频率排序）
set_a <- feat[seq_len(20)]                                    # 特征组A：频率最高的20个特征（字与二元组混合）
set_b <- feat[nchar(feat) == 2][seq_len(20)]                  # 特征组B：频率最高的20个二元组
glm_tab <- NULL                                               # 预留两组的核对结果
for (g_name in c("A", "B"))                                   # 依次处理两组特征
{                                                             # 开始当前特征组
  fs <- if (g_name == "A") set_a else set_b                   # 取出当前组的特征
  Xs <- Xr[, c("(截距)", fs), drop = FALSE]                   # 截距加20个特征的小设计矩阵
  ev <- eigen(crossprod(Xs) / nrow(Xs), symmetric = TRUE,     # 计算X'X/n的特征值
              only.values = TRUE)$values                      # 只需要特征值
  tt <- system.time(                                          # 记录自编程序耗时
    f_small <- gd(logit_fn, logit_gr, rep(0, ncol(Xs)),       # 自编梯度下降，从0出发
                  step = step_use, tol = 1e-7, max_it = 20000, # 收紧阈值，最多两万轮
                  X = Xs, y = yr01, lambda = 0)               # 不加惩罚，与glm()同一模型
  )[["elapsed"]]                                              # 提取耗时
  g_small <- glm(yr01 ~ Xs[, -1], family = binomial)          # 用glm()拟合同一模型
  glm_tab <- rbind(glm_tab, data.frame(                       # 追加当前组结果
    特征组 = g_name,                                          # 组名
    前五个特征 = paste(fs[1:5], collapse = " "),              # 展示部分特征
    条件数 = round(max(ev) / min(ev)),                        # X'X的条件数
    迭代次数 = f_small$iter,                                  # 自编程序迭代次数
    状态 = f_small$message,                                   # 是否达到阈值
    耗时秒 = round(tt, 1),                                    # 自编程序耗时
    glm迭代次数 = g_small$iter,                               # glm的IRLS迭代次数
    系数最大绝对差 = signif(max(abs(f_small$par - coef(g_small))), 3) # 与glm的最大差
  ))                                                          # 结束追加
  if (g_name == "B")                                          # 为条件良好的B组保存系数对照
  {                                                           # 开始保存
    glm_coef <- data.frame(参数 = colnames(Xs),               # 参数名称
                           自编梯度下降 = round(f_small$par, 5), # 自编结果
                           glm = round(unname(coef(g_small)), 5)) # glm结果
  }                                                           # 结束保存
}                                                             # 结束当前特征组
print(glm_tab, row.names = FALSE)                             # 显示两组核对结果
print(head(glm_coef, 8), row.names = FALSE)                   # 显示B组前8个参数
write.csv(glm_tab, "output/tables/tab8_glm_check.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存表8
write.csv(glm_coef, "output/tables/tab8c_glm_coef.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存系数对照

# ---- 6. 测试集评价 ----
prob_lr <- sigmoid(drop(X_all[it, ] %*% fit_lr$par))          # 测试集正向概率
pred_lr <- ifelse(prob_lr > 0.5, "pos", "neg")                # 以0.5为界预测类别
cm_lr <- table(实际 = factor(y_all[it], levels = c("neg", "pos")), # 混淆矩阵行
               预测 = factor(pred_lr, levels = c("neg", "pos")))  # 混淆矩阵列
print(cm_lr)                                                  # 显示混淆矩阵
met_lr <- eval_cls(y_all[it], pred_lr)                        # 计算测试指标
print(round(met_lr, 4))                                       # 显示测试指标
pred_bf <- ifelse(drop(X_all[it, ] %*% f_opt$par) > 0, "pos", "neg") # optim完全收敛解的测试预测
met_bf <- eval_cls(y_all[it], pred_bf)                        # 完全收敛解的测试指标
cat("完全收敛解（BFGS）的测试指标：\n")                       # 说明下一行输出
print(round(met_bf, 4))                                       # 显示对照指标

# ---- 7. 解释：权重最大的正负向特征 ----
w <- fit_lr$par[-1]                                           # 去掉截距后的特征权重
top_pos <- sort(w, decreasing = TRUE)[1:15]                   # 权重最大的15个特征
top_neg <- sort(w)[1:15]                                      # 权重最小的15个特征
coef_tab <- data.frame(                                       # 整理权重表
  好评特征 = names(top_pos), 好评权重 = round(top_pos, 3),     # 正向特征
  差评特征 = names(top_neg), 差评权重 = round(top_neg, 3)      # 负向特征
)                                                             # 结束整理
print(coef_tab, row.names = FALSE)                            # 显示权重表
write.csv(coef_tab, "output/tables/tab9_top_features.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存表9

open_png("output/figures/fig5_top_features.png", 8, 5)        # 打开图5
par(mfrow = c(1, 2), mar = c(4.2, 4.5, 2.5, 1))               # 一行两图，留出左侧标签空间
barplot(rev(top_pos), horiz = TRUE, las = 1, col = "#2f6f9f", # 正向特征横向柱状图
        xlab = "权重", main = "(a) 推高好评概率的特征")       # 坐标轴与标题
barplot(rev(-top_neg), horiz = TRUE, las = 1, col = "#b45f3c", # 负向特征取相反数后作图
        names.arg = rev(names(top_neg)),                      # 标签为特征文字
        xlab = "权重的相反数", main = "(b) 推高差评概率的特征") # 坐标轴与标题
dev.off()                                                     # 关闭图形设备

save(grad_tab, step_tab, step_use, L_bound, lam_tab, best_lam, fit_lr, opt_tab, # 保存后续需要的结果
     glm_tab, glm_coef, prob_lr, pred_lr, cm_lr, met_lr, met_bf, f_opt, coef_tab,
     file = "output/logit_result.RData")                      # 保存位置
write.csv(grad_tab, "output/tables/tab6a_grad_timing.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存梯度对比
write.csv(step_tab, "output/tables/tab6b_step.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存步长比较
write.csv(opt_tab, "output/tables/tab8b_optim_check.csv", row.names = FALSE, fileEncoding = "UTF-8") # 保存optim核对
