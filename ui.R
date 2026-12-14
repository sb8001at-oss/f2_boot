page_sidebar(
  theme = bs_theme(bootswatch = "united"),
  title = "ICH M13B：ブートストラップf2演算",
  sidebar = sidebar(
    accordion(
      open = FALSE,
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
        numericInput("n_iter", "繰り返し回数", value = 5000, min = 2500, max = 50000, step = 1000),
        actionButton("runboot", "演算実行")
      )      
    )
  ),
  
  navset_tab(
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
            title = "すべての製剤でCVは8%以下か？",
            value = textOutput("disCV"),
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
    )
  )
)