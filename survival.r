rm(list=ls())

pacman::p_load(tidyverse,gt,survival,survminer)

# データ読み込み
f_path = file.choose()
dir_path = sub("data.csv","",f_path)
df <- read.csv(file=f_path)

# データ整形&出力
df |>
  mutate(
    id=paste0("マウス",id),
    time=paste0(time,"h"),
    weight=paste0(weight,"g")
    ) |>
  mutate(status=if_else(status==1,"-","+")) |>
  mutate(
    age=
      if_else(
        is.na(birth),
        NA,
        paste0(floor(difftime(Sys.Date(),birth,units="weeks")),"wks")
        ),
    .keep="unused"
    ) |>
  mutate(
    sex=
      case_when(
        is.na(sex) ~ NA,
        sex=="male" ~ "♂",
        sex=="female" ~ "♀"
        )
    ) |>
  gt(rowname_col="id",groupname_col="ctrl") |>
  cols_label(
    time="生存時間",
    status="打ち切り",
    age="週齢",
    sex="性別",
    weight="体重"
    ) |>
  cols_align(align="center") |>
  gtsave(filename="data.png",path=dir_path)

# ログランク検定&一般化ウィルコクソン検定
diff_log <- survdiff(Surv(time,status) ~ ctrl, data=df, rho=0)
diff_wil <- survdiff(Surv(time,status) ~ ctrl, data=df, rho=1)

p_log <- pchisq(diff_log$chisq, length(diff_log$n)-1, lower.tail=FALSE)
p_wil <- pchisq(diff_wil$chisq, length(diff_wil$n)-1, lower.tail=FALSE)

test <- c("Log-rank","Wilcoxon")
chisq <- c(diff_log$chisq,diff_wil$chisq)
p <- c(p_log,p_wil)

data.frame(test,chisq,p) |>
  mutate(test=paste(test,"test")) |>
  gt(groupname_col="test") |>
  fmt_scientific() |>
  cols_label(chisq="χ²") |>
  cols_align(align="center") |>
  gtsave(filename="result.png",path=dir_path)

# カプランマイヤー曲線
survfit(Surv(time, status) ~ ctrl, data=df) |>
  ggsurvplot(data=df)
