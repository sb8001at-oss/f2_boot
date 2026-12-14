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
      dis_CV_decision <- 
        dissolution_mean_table$CV |> max() < 8
      
      temp_dis_list <- list(dissolution_table, dissolution_mean_table, dis15_decision, dis_CV_decision)
      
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
      f2_data(tab1, tab2, time_n) |> round(2)
    })
  
  # f2関数の表示
  output$f2_wo_boot <- renderText(f2_default())
  output$f2_wo_boot_decision <- renderText(ifelse(f2_default() > 50, "50以上で類似", "50以下で非類似"))
  
  
  # ジャックナイフのf2関数の結果
  jackknife <- 
    reactive({
      jackknife_dis(data())
    })
  
  # ジャックナイフf2の平均値
  output$f2_jack <- renderText(jackknife() |> mean() |> round(2))
  
  # 溶出のグラフ（各expのもの）を表示
  output$dis_graph_each <- 
    renderPlot({
      data() |> 
        ggplot(aes(x = time, y = value, color = tablets))+
        geom_point(size = 3)+
        geom_line(linewidth = 1)+
        facet_wrap(~exp)+
        expand_limits(x = 0, y = c(0, 100))+
        labs(x = "時間（分）", y = "溶出率（%）")+
        theme(text = element_text(size = 20))
    })
  
  # 溶出のグラフ（平均値±SD）を表示
  output$dis_graph_ms <- 
    renderPlot({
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
  
  observeEvent(
    input$runboot,{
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
      
      BCa_conf_int <- bootBCa(estimate = f2_default(), boot_estimates = boot_result, jackknife_estimates = jackknife())
      
      p_boot_result <-
        boot_result |> 
        as_tibble() |> 
        ggplot(aes(x=value, color = 1, fill = 1))+
        geom_density()+
        geom_vline(xintercept = meanboot, color = "red", linewidth = 1) +
        geom_vline(xintercept = BCa_conf_int, color = "orange", linewidth = 1) +
        geom_vline(xintercept = 46, color = "lightblue", linewidth = 2) +
        theme(legend.position="none", text = element_text(size = 20)) +
        labs(x = "f2", y = "確率密度", caption = "赤線は平均値，オレンジの線は90%信頼区間，青線は類似性の下限値（46%）")
      
      output$boot_mean <- renderText(meanboot |> round(2))
      output$boot_median <- renderText(medianboot |> round(2)) 
      output$BCa_confint <- renderText(paste(BCa_conf_int[1] |> round(2), "～", BCa_conf_int[2] |> round(2))) 
      output$confint <- renderText({paste(ci[1] |> round(2), "～", ci[2] |> round(2))}) 
      output$similarity <- renderText(ifelse(BCa_conf_int[1] > 46, "類似性：適", "類似性：不適"))
      output$p_boot <- renderPlot(p_boot_result)
  })

  output$dis_table <- renderTable(dis()[[1]])
  output$dis_mean_table <- renderTable(dis()[[2]])
  output$dis15min <- renderText(ifelse(dis()[[3]], "溶出する", "溶出しない"))
  output$disCV <- renderText(ifelse(dis()[[4]], "CVは8％以下", "CV8％以上のものがある"))
  output$boot_decision <- renderText(ifelse(dis()[[3]] | dis()[[4]], "不要", "必要"))
  
  
  # テンプレートのExcelファイルを保存する
  output$downloadData <- downloadHandler(
    filename = "テンプレートExcelファイル.xlsx",
    content = function(file){
      file.copy(file.path("www", "dissolution_example.xlsx"), file)
    }
  )
}