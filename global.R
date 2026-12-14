library(tidyr)
library(dplyr)
library(ggplot2)
library(readxl)
library(bslib)
library(showtext)

font_paths("./")
font_add("noto", "NotoSansJP-VariableFont_wght.ttf")
showtext_auto()


# shinyliveでダウンロードを新しいウィンドウから行わせるための関数
# https://shiny.posit.co/r/components/inputs/download-button/
downloadButton <- function(...) {
  tag <- shiny::downloadButton(...)
  tag$attribs$download <- NULL
  tag
}

default_data <- read_excel("./www/dissolution_example.xlsx") |> pivot_longer(3:8)

colnames(default_data) <- c("exp", "tablets", "time", "value")

default_data$time <- as.numeric(default_data$time)

# アップロードした結果
dissolution_table_default <- 
  default_data |> 
  pivot_wider(names_from = time, values_from = value)

# 平均値と標準偏差の表
dissolution_mean_table_default <- 
  default_data |> 
  group_by(time, tablets) |> 
  summarise(m = mean(value), s = sd(value), cv = sd(value) / mean(value) * 100) |> 
  rename("平均値" = m, "標準偏差" = s, "CV" = cv)

# 15分以上の平均溶出率が85％以上かどうか判定する
dis15_decision_default <-
  (dissolution_mean_table_default |> 
     filter(time >= 15) |> 
     _[1:2, 3] > 85) |> 
  sum() == 2

# SDが8%以上かどうか評価する
dis_CV_decision_default <- 
  dissolution_mean_table_default$CV |> max() < 8

default_dis_ <- list(dissolution_table_default, dissolution_mean_table_default, dis15_decision_default, dis_CV_decision_default)

# f2関数計算のための関数
f2_data <- function(x, y, ntime){
  50 * log10(100 / (1 + sum((x - y) ^ 2) / length(ntime)) ^ 0.5)
}

jackknife_dis <- function(data){
  exp_v <- data$exp |> unique()
  tab_v <- data$tablets |> unique()
  data <- data[order(data$time), ]
  jck <- numeric(length(exp_v) * 2)
  for(i in 1:(length(exp_v))){
    for(j in 1:2){
      data_i <- data[data$exp != exp_v[i] | data$tablets != tab_v[j],]
      mean_i <- tapply(data_i$value, interaction(data_i$tablets, data_i$time), mean) |> data.frame()
      colnames(mean_i) <- "mean_value"
      fa <- rownames(mean_i)
      fa_d <- strsplit(x = fa, split = ".", fixed = TRUE) |> as.data.frame() |> t()
      mean_i$tablets <- fa_d[, 1]
      mean_i$time <- fa_d[, 2]
      mean_i <- mean_i |> pivot_wider(names_from = tablets, values_from = mean_value)
      jck[2 * i + j - 2] <- f2_data(mean_i$test, mean_i$ref, nrow(mean_i))
    }
  }
  jck
}

bootBCa <- function(estimate, boot_estimates, jackknife_estimates, conf = 0.90) {
  set.seed(0)
  # estimate: 元データによる推定値
  # boot_estimates: ブートストラップ標本による推定値のベクトル (長さ B)
  # jackknife_estimates: ジャックナイフ標本（1個抜き）による推定値のベクトル (長さ n)
  
  B <- length(boot_estimates)
  alpha <- (1 - conf) / 2
  
  # 1. バイアス修正パラメータ (z0) の計算
  z0 <- qnorm((sum(boot_estimates < estimate) + sum(boot_estimates == estimate) / 2) / B)
  
  # 2. 加速パラメータ (a) の計算（ジャックナイフ推定値を使用）
  j_mean <- mean(jackknife_estimates)
  diffs <- j_mean - jackknife_estimates
  a <- sum(diffs^3) / (6 * (sum(diffs^2))^(1.5))
  
  # 3. 調整されたパーセンタイルの計算 (α1, α2)
  z_alpha1 <- qnorm(alpha)
  z_alpha2 <- qnorm(1 - alpha)
  
  p1 <- pnorm(z0 + (z0 + z_alpha1) / (1 - a * (z0 + z_alpha1)))
  p2 <- pnorm(z0 + (z0 + z_alpha2) / (1 - a * (z0 + z_alpha2)))
  
  # 4. BCa 信頼区間の取得
  ci <- quantile(boot_estimates, probs = c(p1, p2))
  
  return(ci)
}

calc_f2_boot <- function(data){
  
  data$time <- as.numeric(data$time)
  
  data <- data |> arrange(time)
  v_tablets <- data$tablets |> factor() |> levels()
  v_time <- data$time |> unique()
  v_exp <- data$exp |> unique()
  
  d_tab1_sample <- replicate(length(v_exp), data[data$exp == sample(v_exp, 1) & data$tablets == v_tablets[1], ] |>  _$value) |> apply(1, mean)
  d_tab2_sample <- replicate(length(v_exp), data[data$exp == sample(v_exp, 1) & data$tablets == v_tablets[2], ] |>  _$value) |> apply(1, mean)
  f2_data(d_tab1_sample, d_tab2_sample, length(v_time))
  
}

