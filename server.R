function(input, output, session) {
  
  # データと設定を初期化（reactiveValで設定変更できるようにする）
  data <- reactiveVal(default_data)
  dis <- reactiveVal(default_dis_)
  
  # Excelファイルの読み込み
  observeEvent(
    input$excelfile,
    { 
      req(input$excelfile)
      readed_data <- readxl::read_excel(input$excelfile$datapath, sheet = 1)
      readed_data <- na.omit(readed_data)
      
      if(nrow(readed_data) <= 1){
        showNotification("データが入力されていません", duration = 5, type = "error")
        return(0)
      }
      
      if(nlevels(factor(readed_data$tablets)) != 2 | readed_data$tablets |> factor() |> summary() |> unique() |> length() != 1){
        showNotification("データが不正です。比較する錠剤は2種とし、試験錠数は2種ともに同じ数にして下さい。データに空欄は作らないようにして下さい", duration = 5, type = "error")
        return(0)
      }
      
      readed_data_long <- 
        readed_data |> pivot_longer(3:ncol(readed_data))
      
      colnames(readed_data_long) <- c("exp", "tablets", "time", "value")
      
      if(readed_data_long$time |> grep("min", x = _) |> sum() != 0){
        readed_data_long$time <- readed_data_long$time |> str_remove_all("min") |> as.numeric()
      } else if(readed_data_long$time |> grep("分", x = _) |> sum() != 0){
        readed_data_long$time <- readed_data_long$time |> str_remove_all("分") |> as.numeric()
      } else {
        readed_data_long$time <- readed_data_long$time |> as.numeric()
      }
      
      if(is.na(readed_data_long$time) |> sum() > 0){
        showNotification("時間の単位が不正です。数値のみ，min，分のいずれかとして下さい", duration = 5, type = "error")
      }
      
      readed_data_long$time <- as.numeric(readed_data_long$time)
            
      data(readed_data_long |> arrange(tablets, time))
      
      
      # アップロードした結果
      dissolution_table <- 
        data() |> 
        pivot_wider(names_from = time, values_from = value)
      
      # 平均値と標準偏差の表
      dissolution_mean_table <- 
        data() |> 
        group_by(time, tablets) |> 
        summarise(m = mean(value), s = sd(value), cv = sd(value) / mean(value) * 100) |> 
        rename("平均値" = m, "標準偏差" = s, "CV" = cv)
      
      # 15分以上の平均溶出率が85％以上かどうか判定する
      dis15_decision <-
        (dissolution_mean_table |> 
           filter(time >= 15) |> 
           _[1:2, 3] > 85) |> 
        sum() == 2
      
      if(dissolution_mean_table$time |> as.numeric() |> min() > 15){
        dis15_decision <- FALSE
      }
      
      # SDが8%以上かどうか評価する
      dis_SD_decision <- 
        dissolution_mean_table$`標準偏差` |> max() < 8
      
      temp_dis_list <- list(dissolution_table, dissolution_mean_table, dis15_decision, dis_SD_decision)
      
      dis(temp_dis_list)
    }
  )  

  
  # ブートストラップなしのf2関数の演算結果を返す
  f2_default <- 
    reactive({
      t_f <- data()$tablets |> factor() |> levels()
      tab1 <- data() |> filter(tablets == t_f[1]) |> group_by(time) |> summarise(m = mean(value)) |> arrange(time) |> _$m
      tab2 <- data() |> filter(tablets == t_f[2]) |> group_by(time) |> summarise(m = mean(value)) |> arrange(time) |> _$m
      time_n <- data()$time |> factor() |> nlevels()
      f2_data(tab1, tab2)
    })
  
  # f2関数の表示
  output$f2_wo_boot <- renderText(f2_default() |> round(2))
  output$f2_wo_boot_decision <- renderText(ifelse(f2_default() > 50, "50以上で類似", "50以下で非類似"))
  
  
  # ジャックナイフのf2関数の結果
  jackknife <- 
    reactive({
      jackknife_dis(data())
    })
  
  # ジャックナイフf2の平均値
  output$f2_jack <- renderText(jackknife() |> mean() |> round(2))

  # 溶出のグラフ（各expのもの）を表示  
  plot_dis_each <- reactive({
    req(data())
    data() |> 
      ggplot(aes(x = time, y = value, color = factor(exp)))+
      geom_point(size = 3)+
      geom_line(linewidth = 0.25)+
      facet_wrap(~tablets)+
      expand_limits(x = 0, y = c(0, 100))+
      labs(x = "時間（分）", y = "溶出率（%）")+
      theme(text = element_text(size = 20), legend.title = element_blank())
  })
  
  output$dis_graph_each <- 
    renderPlot({plot_dis_each()})
  
  # 溶出のグラフ（平均値±SD）を表示 
  plot_dis_ms <- reactive({
    req(data())
    data() |> 
      group_by(time, tablets) |> 
      summarise(m = mean(value), s = sd(value)) |> 
      ggplot(aes(x = time, y = m, ymax = m + s, ymin = m - s, color=tablets))+
      geom_point(size = 5)+
      geom_line(linewidth = 1)+
      geom_linerange(linewidth = 1)+
      expand_limits(x = 0, y = c(0, 100))+
      labs(x = "時間（分）", y = "溶出率（%）", caption = "平均値±標準偏差")+
      theme(text = element_text(size = 20))
  })
  
  output$dis_graph_ms <- 
    renderPlot({plot_dis_ms()})
  
  out_boot <- reactiveVal()
  
  observeEvent(
    input$runboot,{
      set.seed(0)
      boot_result <- numeric(input$n_iter)
      
      withProgress(message = '計算を実行中...', value = 0, {
        n <- input$n_iter
        
        for(i in 1:n){
          boot_result[i] <- calc_f2_boot(data())
          incProgress(1/n, detail = paste("ステップ", i, "/", n))
        }
      })
      
      meanboot <- mean(boot_result)
      medianboot <- median(boot_result)
      ci <- boot_result |> quantile(probs = c(0.05, 0.95))
      
      BCa_list <- bootBCa(estimate = f2_default(), boot_estimates = boot_result, jackknife_estimates = jackknife())
      
      
      BCa_conf_int <- BCa_list[[1]]
      
      p_boot_result <-
        boot_result |> 
        as_tibble() |> 
        ggplot(aes(x=value, color = 1, fill = 1))+
        geom_density()+
        geom_vline(xintercept = meanboot, color = "red", linewidth = 1) +
        geom_vline(xintercept = ci, color = "orange", linewidth = 1) +
        geom_vline(xintercept = BCa_conf_int, color = "green", linewidth = 1) +
        geom_vline(xintercept = 46, color = "lightblue", linewidth = 2) +
        theme(legend.position="none", text = element_text(size = 20)) +
        labs(x = "f2", y = "確率密度", caption = "赤線は平均値，オレンジの線は90%信頼区間，緑の線はBCa法による信頼区間，青線は類似性の下限値（46%）")
      
      out_boot(list(boot_result, BCa_list, p_boot_result))
      
      output$boot_mean <- renderText(meanboot |> round(2))
      output$boot_median <- renderText(medianboot |> round(2)) 
      output$BCa_confint <- renderText(paste(BCa_conf_int[1] |> round(2), "～", BCa_conf_int[2] |> round(2))) 
      output$confint <- renderText({paste(ci[1] |> round(2), "～", ci[2] |> round(2))}) 
      output$similarity <- renderText(ifelse(BCa_list[[1]][[1]] >= 46 & medianboot >= 50, "類似性：適", "類似性：不適"))
      output$p_boot <- renderPlot(p_boot_result)
      
      output$BCa_z0 <- renderText(BCa_list[[2]])
      output$BCa_a <- renderText(BCa_list[[3]])
      output$BCa_ci_lower <- renderText(paste0((100 * BCa_list[[4]]) |> round(2), "%"))
      output$BCa_ci_upper <- renderText(paste0((100 * BCa_list[[5]]) |> round(2), "%"))
      
      
      # 報告書作成用のUIを表示する
      output$reportExport <-
        renderUI({
          req(BCa_list)
          downloadButton("report_download", "出力")
      })
  })

  output$dis_table <- renderTable(dis()[[1]])
  output$dis_mean_table <- renderTable(dis()[[2]])
  output$dis15min <- renderText(ifelse(dis()[[3]], "溶出する", "溶出しない"))
  output$disSD <- renderText(ifelse(dis()[[4]], "SDは8％以下", "SD8％以上のものがある"))
  output$boot_decision <- renderText(ifelse(dis()[[3]] | dis()[[4]], "不要", "必要"))
  
  
  # テンプレートのExcelファイルを保存する
  output$downloadData <- downloadHandler(
    filename = "テンプレートExcelファイル.xlsx",
    content = function(file){
      file.copy(file.path("www", "dissolution_example.xlsx"), file)
    }
  )
  
  # Wordファイルのレポートを作成し，保存する
  output$report_download <-
    downloadHandler(
      filename = function(){
        paste0(input$reportTitle, ".docx")
      },
      
      content = function(file){
        doc <-
          word_output_f(
            title = input$reportTitle,
            raw_dis = data(),
            dis_mean_table = dis()[[2]],
            dis_sd_decision = dis()[[4]],
            dis15_decision = dis()[[3]],
            f2_default = f2_default(),
            jackknife = jackknife(),
            plot_each = plot_dis_each(),
            plot_ms = plot_dis_ms(),
            plot_boot = out_boot()[[3]],
            boot_rep = input$n_iter,
            boot_mean = out_boot()[[1]] |> mean(),
            boot_median = out_boot()[[1]] |> median(),
            boot_ci = out_boot()[[1]] |> quantile(probs = c(0.05, 0.95)),
            BCa_ci = out_boot()[[2]][[1]],
            BCa_z0 = out_boot()[[2]][[2]],
            BCa_a = out_boot()[[2]][[3]],
            BCa_alpha = c(out_boot()[[2]][[4]], out_boot()[[2]][[5]])
          )
        
        print(doc, target = file)
      }
    )
}