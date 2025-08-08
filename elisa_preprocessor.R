rm(list=ls())

pacman::p_load(tidyverse,gt)

# データ読み込み
f_path = file.choose()
dir_path = sub("data.csv","",f_path)
df <- read.csv(file=f_path)

# 生データ出力
df |> gt() |> gtsave(filename="data_unformatted.png",path=dir_path)

# 実測値の列の範囲
start <- grep("^dilution.",names(df))
end <- ncol(df)

# ヘッダー加工
initial_dilution <- as.numeric(gsub("dilution.","",names(df)[start]))
names(df)[start:end] <- initial_dilution*2^(0:(end-start))

# ブランク処理&データ整形
df |>
  filter(category=="blank") |>
  dplyr::select(all_of(start:(start+1))) |>
  summarise(mean_value=mean(c_across(cols=everything()),na.rm=TRUE)) |>
  pull(mean_value) -> blank_mean
df |>
  filter(category!="") |>
  mutate(across(all_of(start:end),~.-blank_mean)) |>
  filter(category!="blank") |>
  pivot_longer(cols=start:end,names_to="dilution",values_to="OD") |>
  mutate(dilution=as.numeric(dilution)) -> df

# プロット(No-fitting)
my_colors <- c("#4E79A7", "#F28E2B", "#E15759")
df |>
  ggplot(aes(x=dilution,y=OD,group=id,color=category)) +
  geom_point() +
  geom_line() +
  scale_color_manual(values = my_colors) +
  labs(x="Dilution",y="OD",color="") +
  scale_x_log10() +
  theme_minimal()
# ggsave(filename=paste0(dir_path,"graph.png"))

# 中間データ出力
df |> write.csv(file=paste0(dir_path,"data_formatted.csv"),row.names=FALSE)
