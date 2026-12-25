library(tidyr)
library(dplyr)
library(ggplot2)
library(readxl)
library(bslib)
library(showtext)
library(officer)
library(zip)

# システムの zip コマンドおよび bsdtar の使用を無効化し、zip パッケージを使わせる
options("openxlsx2.no_utils_zip" = TRUE)
options("openxlsx2.no_bsdtar" = TRUE)
options("openxlsx2.no_maybe_zip" = TRUE)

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
dis_SD_decision_default <- 
  dissolution_mean_table_default$`標準偏差` |> max() < 8

default_dis_ <- list(dissolution_table_default, dissolution_mean_table_default, dis15_decision_default, dis_SD_decision_default)

# f2関数計算のための関数
f2_data <- function(x, y){
  50 * log10(100 / sqrt(1 + mean((x - y) ^ 2)))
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
      jck[2 * i + j - 2] <- f2_data(mean_i$test, mean_i$ref)
    }
  }
  jck
}

bootBCa <- function(estimate, boot_estimates, jackknife_estimates, conf = 0.90) {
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
  
  return(list(ci, z0, a, p1, p2))
}

calc_f2_boot <- function(data){
  data$time <- as.numeric(data$time)
  
  data <- data |> arrange(time)
  v_tablets <- data$tablets |> factor() |> levels()
  v_time <- data$time |> unique()
  v_exp <- data$exp |> unique()
  
  d_tab1_sample <- replicate(length(v_exp), data[data$exp == sample(v_exp, 1) & data$tablets == v_tablets[1], ] |>  _$value) |> apply(1, mean)
  d_tab2_sample <- replicate(length(v_exp), data[data$exp == sample(v_exp, 1) & data$tablets == v_tablets[2], ] |>  _$value) |> apply(1, mean)
  f2_data(d_tab1_sample, d_tab2_sample)
  
}

# Wordでレポートを出力するための関数
word_output_f <- 
  function(
    title,
    raw_dis,
    dis_mean_table,
    dis_sd_decision,
    dis15_decision,
    f2_default,
    jackknife,
    plot_each,
    plot_ms,
    plot_boot,
    boot_rep,
    boot_mean,
    boot_median,
    boot_ci,
    BCa_ci,
    BCa_z0,
    BCa_a,
    BCa_alpha
  ) {
    posixct_to_string <- function(x) {
      format(x, "%Y/%m/%d %H:%M:%S")
    }
    
    dis15_flag_text <- 
      ifelse(
        dis_sd_decision,
        return(NULL),
        "・15分以内に85%以上溶出しない製剤があるため，f2関数での評価が必要（f2≧50で類似）．"
      )
    
    SD_flag_text <- 
      ifelse(
        dis_sd_decision,
        return(NULL),
        "・標準偏差が8%を超える時点があるため，ブートストラップ法によるf2の評価が必要
    （ブートストラップf2の90%信頼区間の下限値が46以上、中央値が50以上で類似）。）"
      )
    
    f2_def <- 
      fpar(
        "生データから演算したf2関数の値：", 
        f2_default |> run_wordtext(style_id = "boldred0")
      )
    
    f2_jkn <- 
      fpar(
        "ジャックナイフ法の個々のf2：", jackknife |> round(2) |> paste(collapse = ", ")
      )
    
    f2_jkn_mean <- 
      fpar(
        "ジャックナイフ法の平均のf2：",  jackknife |> mean() |> run_wordtext(style_id = "boldred0")
      )
    
    boot_f2_judge <-
      ifelse(
        boot_ci[1] >= 46 & boot_median >= 50,
        "ブートストラップ法による90%信頼区間の下限が46以上，中央値（代表値）が50以上で，両製剤の溶出挙動は類似と判定しました．",
        "類似性の判定基準（90%信頼区間の下限が46以上，中央値（代表値）が50以上）を満たさなかったため，両製剤の溶出挙動は類似ではありません．")
    
    BCa_f2_judge <-
      ifelse(
        BCa_ci[1] >= 46 & boot_median >= 50,
        "ブートストラップ法（BCa補正）による90%信頼区間の下限が46以上，中央値（代表値）が50以上で，両製剤の溶出挙動は類似と判定しました．",
        "類似性の判定基準（90%信頼区間（BCa補正）の下限が46以上，中央値（代表値）が50以上）を満たさなかったため，両製剤の溶出挙動は類似ではありません．")
    
    
    docobj <- 
      read_docx("./www/Word_Template_empty.dotx") |> 
      body_add_par(title, style = "Title") |> 
      body_add_par(paste0("この分析は", Sys.time() |> posixct_to_string(), "に実施しました．"), style = "Normal") |> 
      body_add_par("はじめに", style = "heading 1") |> 
      body_add_par(
        "以下の溶出挙動（試験製剤（test）及び標準製剤（reference））について，
    15分以内に85%以上溶出しない製剤があり、
    溶出率の標準偏差が8%を超える時点が含まれていたため，ブートストラップ法にて
    溶出率の類似性を評価した．ICH M13Bでは，ブートストラップ法により計算した
    f2関数の代表値（中央値）が50以上，かつf2関数の90%信頼区間の下側が46以上のとき
    溶出挙動が類似すると判定することができる．", style = "Normal") |> 
      body_add_par("M13Bのリンク：https://www.pmda.go.jp/int-activities/int-harmony/ich/0107.html", style = "Annotation") |> 
      body_add_par("溶出率の生データ", style="heading 3") |> 
      body_add_table(raw_dis, style = "Table Grid") |> 
      body_add_par(dis15_flag_text, style = "Normal") |> 
      body_add_par("溶出率の平均値/標準偏差", style="heading 3") |> 
      body_add_table(dis_mean_table, style = "Table Grid") |> 
      body_add_par(SD_flag_text, style = "Normal") |> 
      body_add_par("個々の錠剤の溶出率（%）", style = "heading 3") |> 
      body_add_gg(plot_each, width = 7.5) |> 
      body_add_par("試験製剤・標準製剤の溶出率（平均値±標準偏差，%）", style = "heading 3") |> 
      body_add_gg(plot_ms, width = 7.5) |> 
      body_add_par("生データから計算したf2", style = "heading 3") |> 
      body_add_fpar(f2_def, style = "Normal") |> 
      body_add_par("ジャックナイフ法で計算したf2", style = "heading 3") |> 
      body_add_fpar(f2_jkn, style = "Normal") |> 
      body_add_fpar(f2_jkn_mean, style = "Normal") |> 
      body_add_par(
        "ジャックナイフ法はすべてのデータから1データを取り除いて集計値を計算し、
    代表値からのバイアスを評価するときに用いられる方法です。f2関数では、
    試験製剤の1番目、2番目…、標準製剤の1番目、2番目…と一つづつ錠剤のデータを取り除いて
    f2を計算します。n=12のf2をジャックナイフ法で評価する場合、試験製剤・標準製剤を
    1つづつ取り除いた24の計算値が得られます。通常の演算値（上の項の値）と
    ジャックナイフ法で計算した値の平均値を比較することで、バイアスの大きさを
    評価することができます。このジャックナイフ法はブートストラップにBCa法に
    よる補正を適用する際に利用します。", style = "Annotation") |> 
      body_add_par("参考：https://jp.mathworks.com/help/stats/resampling-techniques.html", style = "Annotation") |> 
      body_add_par("ブートストラップ法によるf2の評価", style = "heading 2") |> 
      body_add_par("ブートストラップサンプルの分布", style = "heading 3") |> 
      body_add_gg(plot_boot, width = 7.5, height = 6) |> 
      body_add_par("ブートストラップf2の結果（シード値：0）", style = "heading 3") |> 
      body_add_par(paste0("ブートストラップの繰り返し回数：", boot_rep), style = "Normal") |> 
      body_add_par(paste0("ブートストラップf2の代表値（平均値）：", boot_mean |> round(2)), style = "Normal") |> 
      body_add_par(paste0("ブートストラップf2の代表値（中央値）：", boot_median |> round(2)), style = "Normal") |> 
      body_add_par(paste0("ブートストラップf2の90%信頼区間：", boot_ci[1] |> round(2), "～", boot_ci[2] |> round(2)), style = "Normal") |> 
      body_add_par(paste0("ブートストラップf2の90%信頼区間（BCa補正）：", BCa_ci[1] |> round(2), "~", BCa_ci[2] |> round(2)), style = "Normal") |> 
      body_add_par(paste0("BCa補正のバイアス補正係数（z0）：", BCa_z0 |> round(6)), style = "Normal") |> 
      body_add_par(paste0("BCa補正の加速パラメータ（a）：", BCa_a |> round(6)), style = "Normal") |> 
      body_add_par(paste0("BCa補正後の下側-上側パーセンタイル値：", BCa_alpha[1] |> round(4), "～", BCa_alpha[2] |> round(4)), style = "Normal") |> 
      body_add_par(BCa_f2_judge, style = "bold_red") |> 
      body_add_par(boot_f2_judge, style = "Normal") |> 
      body_add_par(
        "バイアス補正係数z0や加速パラメータaが著しく大きい場合にはBCa補正による補正量が大きくなるため，
    ブートストラップ法の補正前の90%信頼区間，z0，a，BCa補正後のパーセンタイル値も
    報告するとよいでしょう．", style = "Annotation") |> 
      body_add_break() |> 
      body_add_par("BCa補正について", style = "heading 6") |> 
      body_add_par(
        "BCa（Bias-corrected and accelerated bootstrap intervals）補正はEfron（1987）（https://www.jstor.org/stable/2289144）
        で説明されている，ブートストラップ法の信頼区間に関する補正の手法です．
        ブートストラップによるサンプリングでは，外れ値や演算（f2関数など）の非線形性の影響により，
        サンプルの分布が左右対称ではなく，左右に歪みます．また，データから計算した演算値（生データから計算したf2など）
        と比較し，ブートストラップサンプルの代表値がずれることがあります．この歪み・ずれを補正する方法が
        BCa補正です．バイアス補正係数z0は生データから計算したf2がブートストラップサンプルの何%分位点に存在するか，から
        計算する係数，加速パラメータaはジャックナイフ推定値から評価する値です．このz0とaを用いて，信頼区間を評価する分位点を
        補正することで，信頼区間を補正します．分位点を補正するというのは，例えば90%信頼区間であれば下側5%，上側95%の
        分位点を評価に用いますが，この分位点を下側7%，上側97.5%などに補正する，ということです．補正を行うことで被覆確率
        （同じ母集団からの標本抽出と信頼区間の算出を繰り返した場合に、算出された信頼区間が真の母数を含む割合）を高めることができるとされています．
        BCa補正の他にStudentized bootstrap法のような補正もあります．時と場合により補正後の被覆確率は変わりますので，
        適切なものを選択すると良いとされています．f2の場合にはBCa補正後の信頼区間を評価するとされており（https://www.pmda.go.jp/files/000275056.pdf参照），補正前の
        ブートストラップ信頼区間は必ずしも必要ではないかもしれませんが，補正について評価するため，z0やa，補正後のパーセンタイル値を
        記録しておくとよいでしょう．", style = "Annotation")
    
    docobj
  }
