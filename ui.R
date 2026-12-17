page_sidebar(
  theme = bs_theme(bootswatch = "united"),
  title = "ICH M13B：ブートストラップf2演算",
  sidebar = sidebar(
    accordion(
      open = "ブートストラップの演算",
      multiple = FALSE,
    
      accordion_panel(
        "Excelファイルを読み込む",
        fileInput("excelfile", NULL, accept=".xlsx")
        
      ),
      
      accordion_panel(
        "テンプレートのExcelファイル",
        downloadButton("downloadData", "保存")
      ),
      
      accordion_panel(
        "ブートストラップの演算",
        numericInput("n_iter", "繰り返し回数", value = 5000, min = 5000, max = 50000, step = 1000),
        actionButton("runboot", "演算実行")
      ),
      
      accordion_panel(
        "レポートの出力",
        textInput("reportTitle", "レポートの題名", value = paste(Sys.Date(), "F2関数のブートストラップ評価")),
        uiOutput("reportExport"),
        p("ブートストラップ演算後に出力できるようになります")
      ),
      
      tags$a(href = "https://github.com/sb8001at-oss/f2_boot", icon("github"), "ソースコード", target = "_blank"),
      br(),
      tags$a(href = "https://creativecommons.org/licenses/by-nc-sa/4.0/deed.ja", img(src = "by-nc-sa.png", style = "width: 100px; height: auto;"), target = "_blank")
    )
  ),
  
  navset_tab(
    selected = "入力データのグラフ",
    nav_panel(
      title = "入力データと判定",
      card(
        "ICH M13Bによる判定基準" |> card_header(),
        layout_columns(
          value_box(
            title = "15分以内に85%溶出するか？",
            value = textOutput("dis15min"),
            showcase = bsicons::bs_icon("capsule"),
            theme = "cyan"
          ),
          value_box(
            title = "すべての製剤でSDは8%以下か？",
            value = textOutput("disSD"),
            showcase = bsicons::bs_icon("graph-up"),
            theme = "green"
          ),
          value_box(
            title = "ブートストラップ法によるf2関数の評価",
            value = textOutput("boot_decision"),
            showcase = bsicons::bs_icon("flag"),
            theme = "purple"
          )
        ),
        layout_columns(
          card(
            "読み込んだデータ" |> card_header(),
            tableOutput("dis_table")
          ), 
          card(
            "平均・標準偏差・CV" |> card_header(),
            tableOutput("dis_mean_table")
          )        
        )
      )
    ),
    
    nav_panel(
      title = "入力データのグラフ",
      layout_columns(
        value_box(
          title = "f2関数（ブートストラップなし）",
          value = textOutput("f2_wo_boot"),
          showcase = bsicons::bs_icon("graph-up"),
          theme = "green"
        ),
        
        value_box(
          title = "f2関数（ジャックナイフ平均値）",
          value = textOutput("f2_jack"),
          showcase = bsicons::bs_icon("graph-up"),
          theme = "green"
        ),
        
        value_box(
          title = "f2関数は50以上か？",
          value = textOutput("f2_wo_boot_decision"),
          showcase = bsicons::bs_icon("flag"),
          theme = "purple"
        )
      ),
      
      layout_columns(
        card(
          height = "750px",
          "個々の錠剤の溶出率" |> card_header(),
          plotOutput("dis_graph_each")
        ),
        card(
          height = "750px",
          "平均の溶出率" |> card_header(),
          plotOutput("dis_graph_ms")
        )
      )
    ),
    
    nav_panel(
      title = "ブートストラップf2の結果",
      card(
        "ブートストラップf2結果の要約" |> card_header(),
        layout_columns(
          value_box(
            title = "ブートストラップf2の代表値（平均値）",
            value = textOutput("boot_mean"),
            theme = "green"
          ),
          value_box(
            title = "ブートストラップf2の代表値（中央値）",
            value = textOutput("boot_median"),
            theme = "pink"
          ),
          value_box(
            title = "ブートストラップf2の90%信頼区間",
            value = textOutput("confint"),
            theme = "info"
          ),
          value_box(
            title = "BCa法による90％信頼区間",
            value = textOutput("BCa_confint"),
            theme = "info"
          ),
          value_box(
            title = "類似性の判定",
            value = textOutput("similarity"),
            theme = "purple",
            showcase = bsicons::bs_icon("flag")
          )        
        )
      ),
      card(
        height = "650px",
        "ブートストラップf2の計算結果（グラフ）" |> card_header(),
        plotOutput("p_boot")
      )
    ),
    
    nav_panel(
      title = "BCa法のパラメータ",
      card(
        "パラメータ一覧" |> card_header(),
        layout_columns(
          value_box(
            title = "z0（バイアス補正係数）",
            value = textOutput("BCa_z0"),
            theme = "green"
          ),
          value_box(
            title = "a（加速パラメータ）",
            value = textOutput("BCa_a"),
            theme = "purple"
          ),
          value_box(
            title = "補正後の信頼区間の下限分位点（%）",
            value = textOutput("BCa_ci_lower"),
            theme = "blue"
          ),
          value_box(
            title = "補正後の信頼区間の上限分位点（%）",
            value = textOutput("BCa_ci_upper"),
            theme = "orange"
          )
        )
      ),
      h2("ブートストラップ法について"),
      p("ICH M13Bでは，標準偏差が8%以上となる点がある溶出挙動についてf2関数の評価を行う場合，ブートストラップ法を用いることとされています．
        ブートストラップ法では，試験製剤・標準製剤の各錠剤の溶出率をランダムに再現抽出し，抽出した溶出率についてf2を求めます．
        ブートストラップ法を用いる場合，5000回以上の繰り返し演算が必要です．また，乱数のシード値を示す必要があるとされています．"),
      p("このアプリでは，ブートストラップ法による演算を行います．乱数のシード値は0です．また，BCa法による補正を用いた演算結果を表示します．"),
      h2("BCa法について"),
      p("BCa法はブートストラップ法の演算において，結果の分布が歪む場合に信頼区間を補正する方法の一つです．
        BCa法のパラメータはバイアス補正係数z0と加速パラメータaの2つです．
        z0はf2計算に関するブートストラップ結果の分布とデータからのf2の演算結果がどれだけずれているかを評価する指標です．
        加速パラメータはジャックナイフ推定値から求める，分布の非対称性の度合いを評価するものです．
        この2つを用いて，信頼区間の上限・下限の分位点（90%信頼区間であれば下限が5%，上限が95%）を補正し，補正後の信頼区間を求めます．"),
      p("上に示しているz0がバイアス補正係数，aが加速パラメータで，信頼区間は補正後の信頼区間の下限・上限の分位点です．"),
      p("左タブの「類似性の判定」はICH M13Bに従い，BCa補正後のブートストラップ結果の90%信頼区間を元に評価しています
        （90%信頼区間の下限が46以上，中央値が50以上）．"),
      h4("M13Bのブートストラップ法に関する原文"),
      p("「High variability is defined as an SD >8% at any time point. If high variability is observed for either the additional strength or biobatch strength, then calculation of the 90% confidence interval (CI) for the similarity factor using bootstrapping methodology is recommended. To demonstrate dissolution similarity, the lower bound of the two-sided 90% bootstrapped CI for the similarity factor should be ≥46 and the median f2 from the bootstrapped samples should be ≥50.」"),
      tags$a("即放性経口固形製剤の生物学的同等性：含量追加のバイオウェーバー，9ページ", href = "https://www.pmda.go.jp/files/000282144.pdf"),
      br(),
      tags$a("ICH M13Bに関するBCa法についての記載，13ページ", href = "https://www.pmda.go.jp/files/000275056.pdf"),
      hr(),
      tags$a("このアプリケーションはRとShiny，Shinyliveを用いて作成しました", href = "https://shiny.posit.co/")
    )
  )
)