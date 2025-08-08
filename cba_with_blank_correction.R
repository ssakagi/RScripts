rm(list=ls())

pacman::p_load(tidyverse,nplr)

# データ読み込み
f_path = file.choose()
dir_path = sub("data.csv","",f_path)
df <- read.csv(file=f_path)
std <- df |> filter(type=="std") |> filter(!is.na(conc) & !is.na(MFI))
sample <- df |> filter(type=="sample")

# ブランク補正
std |> filter(conc==0) -> bg
if(nrow(bg)>0){
  std |> filter(conc>0) |> mutate(MFI=MFI-bg$MFI) -> std
  sample |> mutate(MFI=MFI-bg$MFI) -> sample
}

# 目的変数を対数変換
std_logy <- std |> mutate(MFI=log(MFI))
sample_logy <- sample |> mutate(MFI=log(MFI))

# 3係数ロジスティック曲線
model <- nplr(std_logy$conc,std_logy$MFI,npars=3,silent=TRUE)
std |>
  ggplot(aes(x=conc, y=MFI)) +
  geom_line(data = data.frame(
    conc = 10^getXcurve(model),
    MFI = exp(getYcurve(model))
    )) +
  geom_point() +
  scale_x_log10() +
  scale_y_log10() +
  theme_minimal()
# ggsave(filename=paste0(dir_path,"graph.png"))

# 予測値
model |> 
  getEstimates(na.omit(sample_logy$MFI)) |> 
  dplyr::select(conc=x) |> pull(conc) -> conc
sample$conc[1:length(conc)] <- conc
# write.csv(file=paste0(dir_path,"estimates.csv"),row.names=FALSE)
