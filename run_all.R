# =====================================================================
# run_all.R  一键运行全部分析
# 中文酒店评论的情感分类：基于R语言的程序设计与应用
#
# 使用方法：在RStudio中打开 R-Program.Rproj（工作目录自动设为项目根目录），
#           然后打开本文件，点击 Source；或在控制台输入 source("run_all.R")。
# 运行顺序：00_functions -> 01_toy_example -> 02_data_prep -> 03_knn
#           -> 04_logistic -> 05_compare
# 所需程序包：只用R自带的 base、stats、graphics、grDevices、utils，
#           以及R安装时自带的推荐包 class（仅用于核对结果），无需另行安装。
# 主要输出：output/figures/ 下的图1至图6，output/tables/ 下的各表，
#           output/run_log.txt 控制台完整输出。
# =====================================================================

if (!file.exists("data/ChnSentiCorp_htl_all.csv"))            # 检查工作目录是否为项目根目录
{                                                             # 开始处理目录错误
  stop("找不到 data/ChnSentiCorp_htl_all.csv，请先用 setwd() 把工作目录设为项目根目录。")
}                                                             # 结束目录检查
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE) # 建立图形输出文件夹
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)  # 建立表格输出文件夹

log_con <- file("output/run_log.txt", open = "wt", encoding = "UTF-8") # 打开日志文件
sink(log_con, split = TRUE)                                   # 控制台输出同时写入日志
t_all <- system.time(                                         # 记录全部运行时间
{                                                             # 开始按顺序运行
  source("code/00_functions.R", encoding = "UTF-8")           # 自编函数
  source("code/01_toy_example.R", encoding = "UTF-8")         # 简单数值例子
  source("code/02_data_prep.R", encoding = "UTF-8")           # 数据准备
  source("code/03_knn.R", encoding = "UTF-8")                 # 余弦近邻分类
  source("code/04_logistic.R", encoding = "UTF-8")            # 梯度下降Logistic回归
  source("code/05_compare.R", encoding = "UTF-8")             # 综合对比
}                                                             # 结束按顺序运行
)[["elapsed"]]                                                # 提取总耗时
cat("\n全部运行完成，总耗时", round(t_all / 60, 1), "分钟\n")  # 报告总耗时
print(sessionInfo())                                          # 记录R版本与程序包版本
sink()                                                        # 停止写入日志
close(log_con)                                                # 关闭日志文件
