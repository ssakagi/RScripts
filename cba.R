rm(list=ls())

pacman::p_load(tidyverse,gt,drc)

# データ読み込み
f_path = file.choose()
dir_path = sub("data.csv","",f_path)
df <- read.csv(file=f_path)
std <- df |> filter(type=="std") |> filter(!is.na(conc) & !is.na(MFI))
sample <- df |> filter(type=="sample")

# 目的変数を対数変換
std_logy <- std |> mutate(MFI=log(MFI))
sample_logy <- sample |> mutate(MFI=log(MFI))

# 生データ出力
df |> gt() |> gtsave(filename="data_unformatted.png",path=dir_path)

# 予測値
model <- drm(MFI ~ conc, fct = LL.4(), data = std_logy)
res <- ED(model,sample_logy$MFI,type="absolute",display=FALSE)
sample$conc <- res[,"Estimate"]
sample |> gt() |> gtsave(filename="estimates.png",path=dir_path)
# write.csv(file=paste0(dir_path,"estimates.csv"),row.names=FALSE)

# 4係数ロジスティック曲線
a <- model$coefficients
equation <- sprintf("logy = %.2f + (%.2f - %.2f) / (1 + (%.2f / x)^%.2f)", 
                    a[3], a[2], a[3], a[4], a[1])
std |>
  ggplot(aes(x=conc, y=MFI, color=type)) +
  geom_point() +
  stat_function(fun = function(x) exp(a[3]+(a[2]-a[3])/(1+(a[4]/x)^a[1]))) +
  geom_point(data=sample) +
  scale_x_log10() +
  scale_y_log10() +
  theme_minimal() +
  annotate("text", x = 0, y = max(std$MFI), 
           label = equation, 
           hjust = 0,
           size = 3, parse = FALSE) -> g

# R^2の計算
pred <- predict(model, newdata = std_logy)
obs <- std_logy$MFI
ss_res <- sum((obs - pred)^2)
ss_tot <- sum((obs - mean(obs, na.rm = TRUE))^2)
r_squared <- 1 - ss_res / ss_tot
r2_text <- sprintf("R^2 = %.4f", r_squared)
g + annotate("text", x = 0, y = max(std$MFI)*0.7, 
             label = r2_text, 
             hjust = 0, 
             size = 3, parse = FALSE)
# ggsave(filename=paste0(dir_path,"graph.png"))
