# =====================================================================
# 00_functions.R
# 中文酒店评论的情感分类：基于R语言的程序设计与应用
# 本文件只定义自编函数，不读取数据、不产生结果。
# 自编部分：文本清洗、汉字一元/二元切分、词表与文档频率、TF-IDF、
#           余弦相似度（循环版与矩阵版）、近邻投票、Logistic回归的
#           目标函数与梯度、梯度下降优化器、分类评价指标。
# 调用程序包的部分（只用于核对结果）：class::knn()、stats::optim()、
#           stats::glm()，均在后续脚本中调用，不在本文件中使用。
# =====================================================================

# ---------------------------------------------------------------------
# 一、文本表示：从一句评论到一行数值向量
# ---------------------------------------------------------------------

clean_text <- function(x)                                  # 定义文本清洗函数
{                                                          # 开始函数主体
  x[is.na(x)] <- ""                                        # 把缺失评论当作空字符串
  gsub("[^\u4e00-\u9fa5]", "", x)                         # 只保留基本汉字，删除标点、数字和字母
}                                                          # 结束文本清洗函数

tokenize_one <- function(s)                                # 定义单条评论的切分函数
{                                                          # 开始函数主体
  ch <- strsplit(s, "")[[1]]                               # 把字符串拆成单个汉字
  m <- length(ch)                                          # 读取汉字个数
  if (m == 0)                                              # 判断是否为空评论
  {                                                        # 开始处理空评论
    return(character(0))                                   # 空评论没有任何特征
  }                                                        # 结束空评论处理
  if (m == 1)                                              # 判断是否只有一个汉字
  {                                                        # 开始处理单字评论
    return(ch)                                             # 只有一元字，没有二元组
  }                                                        # 结束单字评论处理
  bi <- paste0(ch[-m], ch[-1])                             # 相邻两字拼接成二元组
  c(ch, bi)                                                # 返回一元字与二元组
}                                                          # 结束单条评论的切分函数

tokenize <- function(x)                                    # 定义批量切分函数
{                                                          # 开始函数主体
  lapply(x, tokenize_one)                                  # 对每条评论分别切分，结果为列表
}                                                          # 结束批量切分函数

build_vocab <- function(tok, min_df = 3, max_feat = 2000)  # 定义词表构建函数
{                                                          # 开始函数主体
  u <- unlist(lapply(tok, unique))                         # 每条评论内去重后合并，用于计文档频率
  df <- table(u)                                           # 统计每个特征出现在多少条评论中
  df <- df[df >= min_df]                                   # 删除出现评论数过少的特征
  ord <- order(-as.integer(df), names(df), method = "radix") # 先按频率降序，同频按字节序，结果不受系统语言影响
  df <- df[ord]                                            # 按上述顺序重新排列
  if (length(df) > max_feat)                               # 判断特征是否超过上限
  {                                                        # 开始截取高频特征
    df <- df[seq_len(max_feat)]                            # 只保留文档频率最高的max_feat个特征
  }                                                        # 结束截取高频特征
  data.frame(                                              # 用数据框返回词表
    term = names(df),                                      # 保存特征文字
    df = as.integer(df),                                   # 保存文档频率
    stringsAsFactors = FALSE                               # 保持字符型
  )                                                        # 结束词表数据框
}                                                          # 结束词表构建函数

count_matrix <- function(tok, terms)                       # 定义词频矩阵构建函数
{                                                          # 开始函数主体
  n <- length(tok)                                         # 读取评论条数
  p <- length(terms)                                       # 读取特征个数
  len <- lengths(tok)                                      # 读取每条评论的特征个数
  doc <- rep(seq_len(n), len)                              # 给每个特征标出所属评论编号
  col <- match(unlist(tok), terms)                         # 找到每个特征在词表中的列位置
  keep <- !is.na(col)                                      # 只保留词表中存在的特征
  pos <- doc[keep] + (col[keep] - 1) * n                   # 换算为按列存放矩阵中的位置
  cnt <- tabulate(pos, nbins = n * p)                      # 统计每个位置出现的次数
  C <- matrix(cnt, nrow = n, ncol = p)                     # 还原成n行p列的词频矩阵
  colnames(C) <- terms                                     # 用特征文字命名各列
  C                                                        # 返回词频矩阵
}                                                          # 结束词频矩阵构建函数

idf_fit <- function(C)                                     # 定义逆文档频率计算函数
{                                                          # 开始函数主体
  n <- nrow(C)                                             # 读取训练评论条数
  df <- colSums(C > 0)                                     # 统计每个特征出现的评论数
  log((1 + n) / (1 + df)) + 1                              # 返回平滑后的逆文档频率
}                                                          # 结束逆文档频率计算函数

unit_rows <- function(X)                                   # 定义按行归一化函数
{                                                          # 开始函数主体
  a <- sqrt(rowSums(X^2))                                  # 计算每行向量的长度
  if (any(!is.finite(a)))                                  # 检查是否出现数值异常
  {                                                        # 开始处理数值异常
    stop("向量长度必须为有限数值。")                       # 给出中文错误信息
  }                                                        # 结束数值异常处理
  a[a == 0] <- 1                                           # 零向量保持为零，避免除以零
  X / a                                                    # 每一行分别除以该行长度
}                                                          # 结束按行归一化函数

tfidf_apply <- function(C, idf)                            # 定义TF-IDF转换函数
{                                                          # 开始函数主体
  W <- C                                                   # 复制词频矩阵作为结果容器
  nz <- C > 0                                              # 找到出现次数大于零的位置
  W[nz] <- 1 + log(C[nz])                                  # 词频取对数，削弱重复字词的影响
  W <- sweep(W, 2, idf, "*")                               # 每一列乘以该特征的逆文档频率
  unit_rows(W)                                             # 每行长度化为1，便于计算余弦
}                                                          # 结束TF-IDF转换函数

# ---------------------------------------------------------------------
# 二、余弦相似度与近邻投票（循环版与矩阵版）
# ---------------------------------------------------------------------

sim_loop <- function(Q, X)                                 # 定义循环版相似度函数
{                                                          # 开始函数主体
  U <- unit_rows(Q)                                        # 将查询向量按行归一化
  V <- unit_rows(X)                                        # 将参考向量按行归一化
  S <- matrix(0, nrow(U), nrow(V))                         # 预留查询数乘参考数的结果矩阵
  for (i in seq_len(nrow(U)))                              # 依次处理每一条查询
  {                                                        # 开始处理第i条查询
    for (j in seq_len(nrow(V)))                            # 依次比较每一条参考评论
    {                                                      # 开始计算一对向量的相似度
      S[i, j] <- sum(U[i, ] * V[j, ])                      # 对应坐标相乘后求和
    }                                                      # 结束一对向量的计算
  }                                                        # 结束第i条查询的全部比较
  S                                                        # 返回相似度矩阵
}                                                          # 结束循环版相似度函数

sim_mat <- function(Q, X)                                  # 定义矩阵版相似度函数
{                                                          # 开始函数主体
  U <- unit_rows(Q)                                        # 将查询向量按行归一化
  V <- unit_rows(X)                                        # 将参考向量按行归一化
  tcrossprod(U, V)                                         # 等价于U %*% t(V)，一次得到全部相似度
}                                                          # 结束矩阵版相似度函数

vote_knn <- function(S, y, k = 3)                          # 定义近邻投票函数
{                                                          # 开始函数主体
  if (k < 1 || k > ncol(S) || k != floor(k))               # 检查邻居数是否为合法整数
  {                                                        # 开始处理非法邻居数
    stop("邻居数必须是1到参考样本数之间的整数。")          # 给出中文错误信息
  }                                                        # 结束邻居数检查
  cls <- sort(unique(y))                                   # 固定类别顺序，也是并列时的选择顺序
  pred <- character(nrow(S))                               # 为每条查询预留预测标签
  for (i in seq_len(nrow(S)))                              # 依次处理每条查询
  {                                                        # 开始处理第i条查询
    id <- order(S[i, ], decreasing = TRUE)[seq_len(k)]     # 找到相似度最高的k个位置
    cnt <- table(factor(y[id], levels = cls))              # 统计k个近邻的标签票数
    pred[i] <- cls[which.max(cnt)]                         # 票数最多的类别作为预测
  }                                                        # 结束第i条查询的投票
  pred                                                     # 返回全部预测标签
}                                                          # 结束近邻投票函数

knn_multi_k <- function(S, y, ks)                          # 定义一次排序、多个k同时投票的函数
{                                                          # 开始函数主体
  cls <- sort(unique(y))                                   # 固定类别顺序
  kmax <- max(ks)                                          # 读取最大的邻居数
  P <- matrix("", nrow(S), length(ks))                     # 预留每个k对应的一列预测
  colnames(P) <- paste0("k", ks)                           # 用邻居数命名各列
  for (i in seq_len(nrow(S)))                              # 依次处理每条查询
  {                                                        # 开始处理第i条查询
    id <- order(S[i, ], decreasing = TRUE)[seq_len(kmax)]  # 只排序一次，取前kmax个近邻
    for (j in seq_along(ks))                               # 依次处理每个候选邻居数
    {                                                      # 开始第j个候选值
      cnt <- table(factor(y[id[seq_len(ks[j])]], levels = cls)) # 前ks[j]个近邻的票数
      P[i, j] <- cls[which.max(cnt)]                       # 写入该邻居数下的预测
    }                                                      # 结束第j个候选值
  }                                                        # 结束第i条查询
  P                                                        # 返回预测矩阵
}                                                          # 结束多k投票函数

# ---------------------------------------------------------------------
# 三、Logistic回归：目标函数、梯度与梯度下降优化器
# ---------------------------------------------------------------------

sigmoid <- function(z)                                     # 定义Logistic函数
{                                                          # 开始函数主体
  1 / (1 + exp(-z))                                        # 把任意实数映射到0与1之间
}                                                          # 结束Logistic函数

logit_fn <- function(b, X, y, lambda = 0)                  # 定义带L2惩罚的平均负对数似然
{                                                          # 开始函数主体
  z <- drop(X %*% b)                                       # 计算每条评论的线性得分
  ll <- pmax(z, 0) - z * y + log1p(exp(-abs(z)))           # 稳定地计算每条评论的负对数似然
  pen <- lambda / 2 * sum(b[-1]^2)                         # 截距不参加惩罚
  mean(ll) + pen                                           # 返回平均损失加惩罚项
}                                                          # 结束目标函数

logit_gr <- function(b, X, y, lambda = 0)                  # 定义目标函数的梯度
{                                                          # 开始函数主体
  p <- sigmoid(drop(X %*% b))                              # 计算每条评论预测为正向的概率
  g <- drop(crossprod(X, p - y)) / nrow(X)                 # 计算平均负对数似然的梯度
  g[-1] <- g[-1] + lambda * b[-1]                          # 加上惩罚项的梯度，截距除外
  g                                                        # 返回梯度向量
}                                                          # 结束梯度函数

logit_gr_loop <- function(b, X, y, lambda = 0)             # 定义逐条评论累加的梯度（用于对比）
{                                                          # 开始函数主体
  g <- numeric(length(b))                                  # 预留梯度向量
  for (i in seq_len(nrow(X)))                              # 依次处理每条评论
  {                                                        # 开始处理第i条评论
    pr <- sigmoid(sum(X[i, ] * b))                         # 计算第i条评论的预测概率
    g <- g + (pr - y[i]) * X[i, ]                          # 累加第i条评论对梯度的贡献
  }                                                        # 结束第i条评论
  g <- g / nrow(X)                                         # 求平均
  g[-1] <- g[-1] + lambda * b[-1]                          # 加上惩罚项的梯度
  g                                                        # 返回梯度向量
}                                                          # 结束逐条累加的梯度函数

gd <- function(                                            # 定义课程第二周的通用梯度下降优化器
  fn,                                                      # 接收需要最小化的目标函数
  gr,                                                      # 接收目标函数的梯度函数
  par,                                                     # 接收数值型参数初始值
  step = 0.2,                                              # 设置固定更新步长
  tol = 1e-6,                                              # 设置梯度的停止阈值
  max_it = 2000,                                           # 设置最大迭代次数
  ...                                                      # 接收传给目标函数的额外参数
)                                                          # 结束优化器参数设置
{                                                          # 开始执行通用优化流程
  if (!is.numeric(par) || length(par) < 1)                 # 检查初始参数的类型和长度
  {                                                        # 开始处理不合法的参数输入
    stop("par必须是非空的数值向量")                        # 提示初始参数的输入约定
  }                                                        # 结束初始参数检查
  if (step <= 0 || tol <= 0 || max_it < 1)                 # 检查控制参数是否合法
  {                                                        # 开始处理不合法的控制参数
    stop("步长和阈值须为正，迭代上限至少为1")              # 提示控制参数的输入约定
  }                                                        # 结束控制参数检查
  val <- fn(par, ...)                                      # 计算初始参数处的目标函数值
  g <- gr(par, ...)                                        # 计算初始参数处的梯度
  gn <- max(abs(g))                                        # 计算梯度各分量的最大绝对值
  hist <- matrix(NA_real_, nrow = max_it + 1, ncol = 3)    # 参数有两千多维，轨迹只保存三项状态
  colnames(hist) <- c("iter", "value", "grad_max")         # 设置轨迹表各列名称
  hist[1, ] <- c(0, val, gn)                               # 保存初始状态
  it <- 0                                                  # 初始化已经完成的更新次数
  code <- 1                                                # 默认状态为尚未收敛
  for (k in seq_len(max_it))                               # 最多执行max_it轮
  {                                                        # 开始当前一轮
    if (gn <= tol)                                         # 检查梯度是否已经足够小
    {                                                      # 开始处理收敛状态
      code <- 0                                            # 记录为成功收敛
      break                                                # 结束迭代
    }                                                      # 结束收敛判断
    new <- par - step * g                                  # 沿负梯度方向更新全部参数
    val_new <- fn(new, ...)                                # 计算更新后的目标函数值
    g_new <- gr(new, ...)                                  # 计算更新后的梯度
    bad <- any(!is.finite(new)) || !is.finite(val_new) ||  # 检查参数和函数值是否有限
      any(!is.finite(g_new))                               # 检查梯度是否有限
    if (bad)                                               # 发现数值异常时停止
    {                                                      # 开始处理数值异常
      code <- 2                                            # 记录为数值异常
      break                                                # 保留最后一组有效参数并退出
    }                                                      # 结束数值异常处理
    par <- new                                             # 保存本次更新后的参数
    val <- val_new                                         # 保存本次更新后的函数值
    g <- g_new                                             # 保存供下一轮使用的梯度
    gn <- max(abs(g))                                      # 更新梯度最大绝对值
    it <- k                                                # 记录已经完成的更新次数
    hist[it + 1, ] <- c(it, val, gn)                       # 保存本轮状态
  }                                                        # 结束当前一轮
  if (gn <= tol)                                           # 再检查最后一次更新是否收敛
  {                                                        # 开始处理恰好收敛的情形
    code <- 0                                              # 避免误报未收敛
  }                                                        # 结束最后检查
  msg <- c("梯度达到阈值", "达到最大迭代次数",             # 三种运行状态的文字说明
           "更新出现非有限数值")[code + 1]                 # 按最终状态取出说明
  list(                                                    # 用列表返回结果
    par = par,                                             # 最后一组有效参数
    value = val,                                           # 对应的目标函数值
    grad_max = gn,                                         # 最终梯度最大绝对值
    iter = it,                                             # 实际完成的更新次数
    converged = code == 0,                                 # 是否达到停止标准
    message = msg,                                         # 运行状态说明
    trace = as.data.frame(hist[seq_len(it + 1), , drop = FALSE]) # 有效迭代轨迹
  )                                                        # 结束结果列表
}                                                          # 结束梯度下降优化器

add_intercept <- function(W)                               # 定义添加截距列的函数
{                                                          # 开始函数主体
  cbind(`(截距)` = 1, W)                                    # 在第一列加入全为1的截距列
}                                                          # 结束添加截距列的函数

# ---------------------------------------------------------------------
# 四、分类评价指标
# ---------------------------------------------------------------------

eval_cls <- function(truth, pred)                          # 定义二分类评价函数
{                                                          # 开始函数主体
  truth <- factor(truth, levels = c("neg", "pos"))         # 固定实际类别顺序
  pred <- factor(pred, levels = c("neg", "pos"))           # 固定预测类别顺序
  cm <- table(truth, pred)                                 # 行为实际、列为预测的混淆矩阵
  rec_neg <- cm["neg", "neg"] / sum(cm["neg", ])           # 实际差评中被找出的比例
  rec_pos <- cm["pos", "pos"] / sum(cm["pos", ])           # 实际好评中被找出的比例
  pre_neg <- NA_real_                                      # 无差评预测时精确率记为缺失
  if (sum(cm[, "neg"]) > 0)                                # 检查是否至少有一条差评预测
  {                                                        # 开始计算差评精确率
    pre_neg <- cm["neg", "neg"] / sum(cm[, "neg"])         # 预测为差评中实际为差评的比例
  }                                                        # 结束差评精确率计算
  f1_neg <- 2 * pre_neg * rec_neg / (pre_neg + rec_neg)    # 差评精确率与召回率的调和平均
  c(                                                       # 返回指标向量
    accuracy = sum(diag(cm)) / sum(cm),                    # 准确率
    bal_acc = (rec_neg + rec_pos) / 2,                     # 平衡准确率
    neg_recall = rec_neg,                                  # 差评召回率
    neg_precision = pre_neg,                               # 差评精确率
    neg_f1 = f1_neg                                        # 差评F1值
  )                                                        # 结束指标向量
}                                                          # 结束二分类评价函数

# ---------------------------------------------------------------------
# 五、输出辅助函数（只负责保存图形，不属于核心算法）
# ---------------------------------------------------------------------

open_png <- function(file, width = 7, height = 4.5)        # 定义统一的图形输出函数
{                                                          # 开始函数主体
  os <- Sys.info()[["sysname"]]                            # 读取操作系统名称
  if (os == "Darwin")                                      # 判断是否为macOS
  {                                                        # 开始macOS设置
    png(file, width = width, height = height, units = "in", res = 200, type = "quartz") # 使用quartz设备
    par(family = "PingFang SC")                            # 使用系统自带中文字体
  }                                                        # 结束macOS设置
  else if (os == "Windows")                                # 判断是否为Windows
  {                                                        # 开始Windows设置
    png(file, width = width, height = height, units = "in", res = 200) # 使用默认设备
    windowsFonts(CN = windowsFont("Microsoft YaHei"))      # 注册微软雅黑字体
    par(family = "CN")                                     # 使用中文字体
  }                                                        # 结束Windows设置
  else                                                     # 其余情形按Linux处理
  {                                                        # 开始Linux设置
    png(file, width = width, height = height, units = "in", res = 200, type = "cairo") # 使用cairo设备
    par(family = "Noto Sans CJK SC")                       # 使用思源黑体
  }                                                        # 结束Linux设置
  par(mar = c(4.2, 4.2, 2.5, 1))                           # 设置图形边距
}                                                          # 结束图形输出函数
