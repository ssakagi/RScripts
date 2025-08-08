rm(list=ls())

pacman::p_load(tidyverse,gt)

### 関数定義 ####

# 信号対ノイズ比(SNR)
signal_to_noise <- function(x, y) {
  mean_diff <- abs(mean(x) - mean(y))
  avg_sd <- (sd(x) + sd(y)) / 2
  return(mean_diff / avg_sd)
}

# Cohen's d
cohens_d <- function(x, y) {
  mean_diff <- abs(mean(x) - mean(y))
  pooled_sd <- sqrt(((length(x) - 1) * var(x) + (length(y) - 1) * var(y)) / (length(x) + length(y) - 2))
  return(mean_diff / pooled_sd)
}

### 本体処理 ####

# データ読み込み
f_path = file.choose()
dir_path = sub("data_formatted.csv","",f_path)
df <- read.csv(file=f_path)

# 検定対象の選択(2群)
categories = unique(df$category)
ctrl_category = select.list(
  categories,title="choose which one to treat as control",graphics=TRUE
  )
treat_category = select.list(
  categories,title="choose which one to treat as treatment",graphics=TRUE
  )
df |> filter(category==ctrl_category | category==treat_category) -> df

# 検出器直線範囲(例:0.1～2.0)でフィルタリング
linear_range_min <- 0.1 # 正確にはブランク値で引く必要があるかも
linear_range_max <- 2.0
df_linear <- df |> filter(OD >= linear_range_min & OD <= linear_range_max)

# 各希釈倍率での標準化平均差を計算
dilutions <- unique(df$dilution)
values <- sapply(dilutions, function(d) {
  subset_df <- df_linear |> filter(dilution == d)
  ctrl <- subset_df$OD[subset_df$category == ctrl_category]
  treat <- subset_df$OD[subset_df$category == treat_category]
  if (length(ctrl) < 2 && length(treat) < 2) {
    NA # サンプル数が不足する場合
  } else if (length(ctrl) < 10 || length(treat) < 10) {
    signal_to_noise(ctrl,treat)
  } else {
    cohens_d(ctrl,treat) # Cohen's dはサンプルサイズを考慮(十分なサイズが必要)
  }
})

# 標準化平均差が最大の希釈倍率を選択
best_dilution <- dilutions[which.max(values)]
cat("Selected Dilution:", best_dilution, "\n")

# ウェルチのt検定
subset_df <- df_linear |> filter(dilution == best_dilution)
ctrl <- subset_df$OD[subset_df$category == ctrl_category]
treat <- subset_df$OD[subset_df$category == treat_category]
result <- t.test(ctrl, treat, var.equal = FALSE)
p_value <- result$p.value

# 棒グラフ(平均値±SEM)
subset_df |>
  group_by(category) |>
  summarise(
    Mean = mean(OD, na.rm = TRUE),
    SEM = sd(OD, na.rm = TRUE) / sqrt(length(OD))
  ) -> summary_df
my_colors <- c("#4E79A7", "#F28E2B", "#E15759")
summary_df |>
  ggplot(aes(x = category, y = Mean, fill = category)) +
  geom_bar(stat = "identity", fill = "white", width = 0.4, color = "black") +
  geom_errorbar(aes(ymin = Mean - SEM, ymax = Mean + SEM), width = 0.2) +
  geom_jitter(data = subset_df, aes(x = category, y = OD, color = category), width = 0.02, size = 2) +
  scale_color_manual(values = my_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = paste("ELISA Data at Dilution", best_dilution),
       x = "", y = "Absorbance (OD)") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    panel.grid.major = element_line(color = "grey90"),
    legend.position = "none",
    axis.line = element_line(color = "black", linewidth = 0.5),
    axis.ticks = element_line(color = "black", size = 0.5),
  ) -> g

# p値の表示
y_max <- max(subset_df$OD) * 1.1
g + 
  geom_segment(aes(x = 1, xend = 2, y = y_max, yend = y_max), linewidth = 0.5) +
  annotate("text", x = 1.5, y = y_max*1.1, label = paste("p =", round(p_value, 4)), 
           size = 5)
# ggsave(filename=paste0(dir_path,"barplot.png"))
