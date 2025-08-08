rm(list=ls())

pacman::p_load(tidyverse,gt,drc)

### 関数定義 ####

# EC50の推定
estimate_ec50 <- function(df) {
  tryCatch({
    model <- drm(OD ~ dilution,data=df,fct=LL.3())
    ec50 <- ED(model,50,type="relative",display=FALSE)[1]
    return(ec50)
  }, error = function(e) {
    return(NA)  # フィッティング失敗時はNA
  })
}

### 本体処理 ####

# データ読み込み
f_path = file.choose()
dir_path = sub("data_formatted.csv","",f_path)
df <- read.csv(file=f_path)

# 各サンプルのEC50
df |>
  group_by(id, category) |>
  summarise(EC50=estimate_ec50(cur_data()),.groups="drop") -> ec50_data