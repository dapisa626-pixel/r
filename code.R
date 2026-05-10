循环柱状图
library(ggplot2)
library(readxl)

molehill <- read_excel("C:/Users/yanyu/Desktop/molehill.xlsx")
dat <- as.data.frame(molehill)
c.names <- names(dat)
dat$type <- factor(dat$gradient, levels = c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J"))

# 检查列数
if (ncol(dat) < 46) {
  stop("Not enough columns in the data frame.")
}

# 创建并保存绘图的函数
create_and_save_plot <- function(data, col_name, letters_col) {
  p <- ggplot(data, aes(x = gradient, y = data[, col_name], group = gradient, fill = gradient)) +
    geom_bar(position = position_dodge(width = 1), width = 0.6, stat = "identity", size = 0.75, color = "black") +
    geom_errorbar(
      aes(ymax = data[, col_name] + data[, col_name + 15], ymin = data[, col_name] - data[, col_name + 15]),
      position = position_dodge(width = 0.7),
      width = 0.15,
      size = 1
    ) +
    annotate(
      "text",
      x = rep(unique(data$gradient), each = 1),
      y = rep(data[, col_name] + data[, col_name + 15] + 0.2, each = 1),
      label = letters_col,
      vjust = -0.5,
      size = 9,
      family = "Times New Roman"
    ) +
    labs(x = " ", y = c.names[col_name]) +
    coord_cartesian(ylim = c(0, max(data[, col_name] + data[, col_name + 15] + 0.2) * 1.6)) +
    theme_minimal() +
    theme(
      axis.line = element_line(color = "black", size = 0.5),
      axis.text.x = element_text(angle = 0, hjust = 0.5, color = "black", size = 18, family = "Times New Roman"),
      axis.text.y = element_text(color = "black", size = 20, family = "Times New Roman"),
      axis.title = element_text(size = 18, color = "black", family = "Times New Roman"),
      panel.grid.major = element_line(color = "gray97", linetype = "solid"),  # 主要网格线
      panel.grid.minor = element_blank(),  # 移除次要网格线
      panel.background = element_rect(fill = "white", color = NA),
      panel.border = element_rect(color = "black", fill = NA, size = 1),
      legend.text = element_text(size = 17, family = "Times New Roman")
    ) +
    scale_fill_manual(values = c("A" = "#12264F", "B" = "#4994C4", "C" = "#FAC03D", "D" = "#EA5514", "E" = "#AA0000", 
                                 "F" = "#12264F", "G" = "#4994C4", "H" = "#FAC03D", "I" = "#EA5514", "J" = "#AA0000"))
  
  # 修改了 width 参数，从 7 改为 10，使 x 轴更长
  ggsave(filename = sprintf("%s.png", c.names[col_name]), plot = p, width = 10, height = 3.75)
}

# 循环生成并保存每个变量的图表
for (i in 2:16) {
  letters_col <- dat[, 30 + i]
  create_and_save_plot(dat, i, letters_col)









  


效应值
library(piecewiseSEM)
library(ggplot2)
library(reshape2)
library(dplyr)
library(readxl)

# 替换成你的Excel文件实际路径
litter <- read_excel("C:/Users/yanyu/Desktop/SEM2026.3.5.xlsx", sheet = "D2")

# 定义模型
model <- psem(
  lm(GMD ~AN+MBC+BGB, litter ),
  lm(MBC ~treat+AN+BGB, litter ), 
  lm(BGB ~ treat, litter),
  lm(AN ~ treat, litter ))

    

#模型结果
summary(model, .progressBar = F)

#开始计算直接、间接、总效应
coefs_df <- coefs(model)
print("=== 原始 coefs_df ===")
print(coefs_df)

# 若过滤后无数据，则无法计算路径效应
if (nrow(coefs_df) == 0) {
  stop("过滤后没有有效的单向回归路径。请检查模型或数据。")
}

coefs_df$effect <- coefs_df$Std.Estimate

build_graph <- function(coefs_df) {
  graph <- list()
  for (i in 1:nrow(coefs_df)) {
    from <- coefs_df$Predictor[i]
    to <- coefs_df$Response[i]
    effect <- coefs_df$effect[i]
    if (!is.null(graph[[from]])) {
      graph[[from]] <- rbind(graph[[from]], data.frame(to = to, effect = effect, stringsAsFactors = FALSE))
    } else {
      graph[[from]] <- data.frame(to = to, effect = effect, stringsAsFactors = FALSE)
    }
  }
  return(graph)
}

graph <- build_graph(coefs_df)
print("=== 构建的 graph ===")
print(graph)

find_all_paths <- function(graph, start, end, visited = character()) {
  if (start == end) {
    return(list(c(end)))
  }
  if (!start %in% names(graph)) {
    return(list())
  }
  visited <- c(visited, start)
  paths <- list()
  for (i in 1:nrow(graph[[start]])) {
    next_node <- graph[[start]]$to[i]
    if (!(next_node %in% visited)) {
      sub_paths <- find_all_paths(graph, next_node, end, visited)
      for (sp in sub_paths) {
        paths <- c(paths, list(c(start, sp)))
      }
    }
  }
  return(paths)
}

path_effect <- function(path, graph) {
  eff <- 1
  for (i in 1:(length(path)-1)) {
    from <- path[i]
    to <- path[i+1]
    edge <- graph[[from]]
    eff <- eff * edge$effect[edge$to == to]
  }
  return(eff)
}

compute_all_effects <- function(graph, variables) {
  results <- data.frame(
    predictor = character(),
    outcome = character(),
    direct_effect = numeric(),
    indirect_effect = numeric(),
    total_effect = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (pred in variables) {
    for (outc in variables) {
      if (pred != outc) {
        paths <- find_all_paths(graph, pred, outc)
        
        if (length(paths) > 0) {
          direct_effect <- 0
          indirect_effect <- 0
          for (p in paths) {
            eff <- path_effect(p, graph)
            if (length(p) == 2) {
              direct_effect <- direct_effect + eff
            } else {
              indirect_effect <- indirect_effect + eff
            }
          }
          total_effect <- direct_effect + indirect_effect
          results <- rbind(results, data.frame(
            predictor = pred,
            outcome = outc,
            direct_effect = direct_effect,
            indirect_effect = indirect_effect,
            total_effect = total_effect,
            stringsAsFactors = FALSE
          ))
        }
      }
    }
  }
  return(results)
}

all_vars <- unique(c(coefs_df$Response, coefs_df$Predictor))
effects_df <- compute_all_effects(graph, all_vars)
print("=== 计算的效应结果 effects_df ===")

#整体的计算结果
print(effects_df)

if (nrow(effects_df) == 0) {
  stop("没有计算出任何效应值，请检查路径是否存在。")
}

# 自定义三个效应的展示顺序
metrics_to_show <- c("direct_effect", "indirect_effect", "total_effect")

plot_df <- melt(effects_df, 
                id.vars = c("predictor", "outcome"), 
                measure.vars = metrics_to_show,
                variable.name = "effect_type", 
                value.name = "effect_size")

# 自定义X轴显示顺序及需要显示的指标
plot_df$effect_type <- factor(plot_df$effect_type, levels = metrics_to_show)
desired_order <- c("AN", "MBC", "BGB","treat")

# 只保留指定顺序中的 predictor
plot_df <- plot_df %>% filter(predictor %in% desired_order)

# 将 predictor 转换为因子并按顺序排序
plot_df$predictor <- factor(plot_df$predictor, levels = desired_order)

# 假设 'outcome' 是列名，筛选出 outcome 为 'TRAD' 的行
plot_df_filtered <- plot_df %>% filter(outcome == "GMD")
print(plot_df_filtered)

# 绘图 - 最终版（字号17 + 加粗黑色边框 + 黑色字体）
ggplot(plot_df_filtered, aes(x = predictor, y = effect_size, fill = effect_type)) +
  # 柱状图主体
  geom_bar(stat = "identity", position = "dodge") + 
  # 标题和轴标签
  labs(x = "Predictor", y = "Effect Size (Standardized)", 
       title = "Effects on Treatment: Direct, Indirect, and Total") +
  # 颜色设置（保持不变）
  scale_fill_manual(values = c("direct_effect" ="blue" , 
                               "indirect_effect" = "cyan", 
                               "total_effect" = "#F781BF")) +
  # 主题设置（最终版）
  theme_bw() +
  theme(
    # 所有文字基础设置：字号17 + 黑色
    text = element_text(size = 17, color = "black"),
    # 坐标轴刻度文字：字号17 + 黑色
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 17, color = "black"),
    axis.text.y = element_text(size = 17, color = "black"),
    # 坐标轴标题：字号17 + 黑色
    axis.title.x = element_text(size = 17, color = "black"),
    axis.title.y = element_text(size = 17, color = "black"),
    # 图表标题：字号17 + 黑色
    plot.title = element_text(size = 17, color = "black"),
    # 图例文字：字号17 + 黑色
    legend.text = element_text(size = 17, color = "black"),
    # 加粗黑色边框设置
    panel.border = element_rect(colour = "black", linewidth = 1.2, fill = NA),
    axis.line = element_line(colour = "black", linewidth = 1.2),
    # 其他原有设置保持不变
    legend.title = element_blank()
  ) +
  # 水平线（保持不变）
  geom_hline(yintercept = 0, linetype = "solid", color = "black", size = 0.5) +
  # Y轴范围（保持不变）
  ylim(-1, 1)














散点回归
library(ggplot2)
library(openxlsx)
library(ggpmisc)
setwd("C:/Users/yanyu/Desktop")
FH <- read.xlsx("SEM2026.3.5.xlsx", sheet = "D2", startRow = 1, colNames = TRUE, rowNames = FALSE, detectDates = FALSE, skipEmptyRows = TRUE, skipEmptyCols = TRUE, rows = NULL, cols = NULL, check.names = FALSE, namedRegion = NULL, na.strings = "NA", fillMergedCells = FALSE)
formula <- y ~ x
p <- ggplot(FH, aes(x = MWD ,y = POC)) +
  geom_point(size = 9, alpha = 0.5, color = "red") +
  stat_poly_line(formula = formula, geom = "smooth", level = 0.95, fill = "skyblue", alpha = 0.3) +
  stat_poly_eq(formula = formula, use_label(c("eq", "P", "R2")), method = "lm", p.digits = 3, size = 6.5)  # 设置P值的小数点位数为3
p1 <- p + theme_bw() +
  labs(x = "MWD", y = "POC") +
  theme(
    panel.grid = element_blank(),  # 去掉网格线
    text = element_text(family = "serif", size = 35),  # 设置字体为新罗马字体并调整大小
    axis.text = element_text(color = "black"),  # 设置刻度数字颜色为黑色
    panel.border = element_rect(color = "black", size = 1.5)  # 设置图形
  )
ggsave("scatter_plot.png", plot = p1, width = 8, height = 6, dpi = 300, units = "in")
}

















矩形热图无系数
library(readxl)
library(Hmisc)    # 用于批量计算相关系数和p值
library(gplots)   # 用于高级热图绘制
library(dplyr)

# 读取数据（确保文件路径正确）
data1 <- read_excel("C:/Users/yanyu/Desktop/24pc~simpson-canoco.xlsx", sheet = 3)
data2 <- read_excel("C:/Users/yanyu/Desktop/24pc~simpson-canoco.xlsx", sheet = 4)

# 转换为数值矩阵（排除非数值列）
data1_num <- as.matrix(select_if(data1, is.numeric))
data2_num <- as.matrix(select_if(data2, is.numeric))

# 检查数据维度是否匹配
if(ncol(data1_num) == 0 | ncol(data2_num) == 0) {
  stop("数据中无有效数值列")
}

# 初始化存储矩阵
n1 <- ncol(data1_num)
n2 <- ncol(data2_num)
corr_matrix <- matrix(NA, nrow = n2, ncol = n1)
pval_matrix <- matrix(NA, nrow = n2, ncol = n1)

# 批量计算相关系数和p值
for(i in 1:n2) {
  for(j in 1:n1) {
    test_result <- rcorr(cbind(data2_num[,i], data1_num[,j]), type = "pearson")
    corr_matrix[i,j] <- test_result$r[1,2]
    pval_matrix[i,j] <- test_result$P[1,2]
  }
}

# 定义显著性标记函数
mark_sig <- function(pval) {
  if(pval < 0.001) return("***")
  if(pval < 0.01) return("**")
  if(pval < 0.05) return("*")
  return("")  # 无显著性时显示空字符串，而非空格
}

# 生成显著性矩阵
sig_matrix <- apply(pval_matrix, c(1,2), mark_sig)

# 创建颜色方案（红-白-蓝）
colormap <- colorRampPalette(c("#4393C3FF", "white", "#D6604DFF"))(100)

# 绘制热图（核心修改：cellnote只保留星号）
heatmap.2(
  corr_matrix,
  cellnote = sig_matrix,  # 仅显示显著性星号，无相关系数
  notecol = "black",
  main = "Sheet2 vs Sheet1 Correlation Heatmap",
  xlab = "Sheet1 Metrics",
  ylab = "Sheet2 Metrics",
  col = colormap,
  breaks = seq(-1,1,length.out=101),
  key = FALSE,
  dendrogram = "none",
  Rowv = FALSE,
  Colv = FALSE,
  trace = "none",
  cell.size = 0.2,
  margins = c(10,15),
  cexRow = 0.8,
  cexCol = 0.8,
  sepcolor = "black",
  sepwidth = c(0.001,0.001),
  na.color = "grey90"
)

# 添加图例
legend("topright",
       legend = c("***","**","*"),
       col = "black",
       pch = 15,
       pt.cex = 2,
       bty = "n",
       title = "Significance Level",
       title.adj = 0)

















三角热图
getwd()
setwd("C:/Users/yanyu/Desktop")
library(readxl)
library(corrplot)
hot <- read_excel("C:/Users/yanyu/Desktop/trianglehot.xlsx", sheet = "1")
M <- cor(hot)
testRes <- cor.mtest(hot, conf.level = 0.95)
cor.plot <- corrplot(
  corr = M, p.mat = testRes$p, type = "upper",
  tl.pos = "lt", tl.col = "black", 
  insig = "label_sig", sig.level = c(.01, .05),
  pch.cex = 1, pch.col = "black", order = "AOE",
  family = "serif" 
)




















结构方程模型
library(piecewiseSEM) 
library(readxl)
eq <- read_excel("C:/Users/yanyu/Desktop/SEM2026.3.5.xlsx", sheet = "D1")
model <- psem(
  lm(HR~MBC,eq),
  lm(AR~BGB+C+treat,eq),
  lm(BGB ~ C+SWC+SD, eq ),
  lm(MBC ~ SD+ni, eq ),
  lm(C ~ treat, eq ),
  lm(SWC ~ treat, eq ),
  lm(ni ~ treat, eq ),
  lm(SD ~ treat, eq )
)
summary(model, .progressBar = F)
plot(model)




















堆积柱状图
library(readxl)
library(ggplot2)
library(ggprism)
library(reshape2)
library(ggalluvial)
library(dplyr)  # 用于分组统计

# ====================== 1. 数据读取与预处理 ======================
# 读取原始数据（结构：gradient(处理) + Rep(重复列，可选) + AD/BD/CD/DD/ED/FD）
data <- read_excel("C:/Users/yanyu/Desktop/堆积.xlsx", sheet = "1")

# 定义处理列名
treat_col <- "gradient"  

# 提取粒径列（排除处理列和重复列，保留AD~FD）
# 若你的数据没有单独的"Rep"列，仅需保留 treat_col 即可
grain_cols <- colnames(data)[-which(colnames(data) %in% c(treat_col, "Rep"))]  

# ====================== 2. 宽数据转长数据（保留所有重复）======================
df_raw <- melt(
  data[, c(treat_col, grain_cols)],  # 仅保留处理列和粒径列
  id.vars = treat_col,
  variable.name = "Grain_size",     # 粒径类别（AD~FD）
  value.name = "Value"              # 原始测量值
)

# ====================== 3. 按6次重复计算均值+标准误（核心）======================
df_summary <- df_raw %>%
  group_by(.data[[treat_col]], Grain_size) %>%
  summarise(
    n = n(),  # 校验重复数（应输出6，可用于检查数据）
    mean_val = sum(Value),  # 该处理×粒径的总和（用于算占比）
    sd_val = sd(Value),     # 标准差
    se_val = sd_val/sqrt(6),# 标准误（固定按6次重复计算）
    .groups = "drop"
  )

# 打印重复数校验（确认每个处理×粒径的重复数是否为6）
cat("每个处理×粒径的重复数：\n")
print(unique(df_summary$n))  # 正常应输出6，若有其他值需检查数据

# 按处理分组，计算每个处理下所有粒径的总和（用于占比归一化）
df_total <- df_summary %>%
  group_by(.data[[treat_col]]) %>%
  summarise(total = sum(mean_val), .groups = "drop")

# 合并数据，计算占比均值+占比标准误
df_final <- df_summary %>%
  left_join(df_total, by = treat_col) %>%
  mutate(
    Proportion = (mean_val / total) * 100,  # 占比均值（%）
    Proportion_se = (se_val / total) * 100  # 占比标准误（%）
  )

# ====================== 4. 设置因子水平（保证绘图顺序）======================
df_final[[treat_col]] <- factor(df_final[[treat_col]], levels = c("ctrl", "T1", "T2", "T3", "T4", "LE", "P"))
df_final$Grain_size <- factor(df_final$Grain_size, levels = grain_cols)  # 保持AD~FD顺序

# ====================== 5. 绘制冲积图（移除误差棒） ======================
p <- ggplot(df_final, 
            aes(x = .data[[treat_col]], 
                y = Proportion, 
                fill = Grain_size, 
                stratum = Grain_size, 
                alluvium = Grain_size)) +
  # 冲积图柱子（白色边框）
  geom_stratum(width = 0.7, color = 'white', size = 0.6) +
  # 冲积图流动连线（半透明）
  geom_alluvium(alpha = 0.6, width = 0.7, curve_type = "linear")

# ====================== 6. 美化图表 ======================
grain_col <- c(
  "AW" = "#8fabdd", "BW" = "#a8d18d", "CW" = "#ffe698",
  "DW" = "#dbdbdb", "EW" = "#e88873", "FW" = "#9979c4"
)

p1 <- p + 
  scale_fill_manual(values = grain_col, name = "Grain Size") +
  xlab(label = "") +
  ylab(label = "Proportion of aggregate size (%)") +
  theme_classic() + 
  theme(
    legend.title = element_text(size = 14, face = "bold"),
    legend.text = element_text(size = 14, face = "bold"),
    axis.text = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold")
  )

# 显示图表
print(p1)

# 保存图表
ggsave(filename = "Fig1B_with_errorbar_6rep.pdf", width = 8, height = 6, plot = p1)




















