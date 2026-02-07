

analisi_strutturale<-function(object, ...){
  
  arguments <- list(...)
  if (sum(names(arguments)=="k")==0){k=10} else {k <- arguments$k}
  if (sum(names(arguments)=="verbose")==0){verbose <- TRUE} else {verbose <- FALSE}


  var1<-group_by(object, cod_aereoporto)
  
  var2<-summarize(var1,
                  count = n()
  )
  
  result <- object %>%
    group_by(tipo_trasp) %>%
    summarise(
      sum_pass = sum(as.integer(num_voli)),
      .groups = "drop"  # Control the grouping structure in the result
    )
  
  result2 <- object %>%
    group_by(arrivi_part) %>%
    summarise(
      sum_ar_part = sum(as.integer(num_voli)),
      .groups = "drop"  # Control the grouping structure in the result
    )
  
  
  
  new_db<-select(object, cod_aereoporto, anno, arrivi_part, num_voli)
  new_db_23_de<-filter(new_db, anno == 2023, arrivi_part == "DE")
  new_db_23_ar<-filter(new_db, anno == 2023, arrivi_part == "AR")
  new_db_24_de<-filter(new_db, anno == 2024, arrivi_part == "DE")
  new_db_24_ar<-filter(new_db, anno == 2024, arrivi_part == "AR")
  
  result3 <- new_db_23_de %>% 
    group_by(cod_aereoporto)  %>%
    summarise(
     sum_voli = sum(num_voli, na.rm = TRUE)
    )

 # print(result3, n = 1000)
  
  result4 <- new_db_23_ar %>%
    group_by(cod_aereoporto) %>%
    summarise(
      sum_voli = sum(num_voli, na.rm = TRUE)
    )
  
  result5 <- new_db_24_de %>%
    group_by(cod_aereoporto) %>%
    summarise(
      sum_voli = sum(num_voli, na.rm = TRUE)
    )
  
  result6 <- new_db_24_ar %>%
    group_by(cod_aereoporto) %>%
    summarise(
      sum_voli = sum(num_voli, na.rm = TRUE)
    )

  riga_massima_de_2023 <- result3 %>%
    slice(which.max(sum_voli))
  riga_massima_ar_2023 <- result4 %>%
    slice(which.max(sum_voli))
  riga_minima_de_2023 <- result3 %>%
    slice(which.min(sum_voli))
  riga_minima_ar_2023 <- result4 %>%
    slice(which.min(sum_voli))
  
  riga_massima_de_2024 <- result5 %>%
    slice(which.max(sum_voli))
  riga_massima_ar_2024 <- result6 %>%
    slice(which.max(sum_voli))
  riga_minima_de_2024 <- result5 %>%
    slice(which.min(sum_voli))
  riga_minima_ar_2024 <- result6 %>%
    slice(which.min(sum_voli))
  
  mainInfo= toupper("Informazioni generali sul dataset:\n\n")
  mainInfo[length(mainInfo)+1]=paste("Periodo raccolta dati            ",min(object$anno,na.rm=T),":",max(object$anno,na.rm=T),"\n")
  mainInfo[length(mainInfo)+1]=paste("Codici aereoporti rilevati       ", var2[1,1], var2[2,1], var2[3,1], "\n")
  mainInfo[length(mainInfo)+1]=paste("Numero aerei cargo               ", result[2,1] ,"    " , result[2,2], "\n")
  mainInfo[length(mainInfo)+1]=paste("Numero aerei di linea            ", result[1,1] ," " , result[1,2], "\n")
  mainInfo[length(mainInfo)+1]=paste("Numero partenze internazionali   ", result2[2,1], "  ",  result2[2,2],"\n")
  mainInfo[length(mainInfo)+1]=paste("Numero arrivi internazionali     ", result2[1,1], "   ", result2[1,2] , "\n\n")
  
  if (isTRUE(verbose)){cat(mainInfo)}
  
  mainInfo= toupper("Nell'anno 2023 : \n")
  mainInfo[length(mainInfo)+1]=paste("L'aereopororto con più partenze :       ", riga_massima_de_2023, "\n")
  mainInfo[length(mainInfo)+1]=paste("L'aereopororto con meno partenze :       ", riga_minima_de_2023, "\n")
  mainInfo[length(mainInfo)+1]=paste("L'aereoporto con più arrivi   :       ", riga_massima_ar_2023, "\n")
  mainInfo[length(mainInfo)+1]=paste("L'aereoporto con meno arrivi   :       ", riga_minima_ar_2023, "\n\n")
  
  if (isTRUE(verbose)){cat(mainInfo)}
  
  mainInfo= toupper("Nell'anno 2024 : \n")
  mainInfo[length(mainInfo)+1]=paste("L'aereoporto con più partenze :       ", riga_massima_de_2024, "\n")
  mainInfo[length(mainInfo)+1]=paste("L'aereoporto con meno partenze :       ", riga_minima_de_2024, "\n")
  mainInfo[length(mainInfo)+1]=paste("L'aereoporto con più arrivi   :       ", riga_massima_ar_2024, "\n")
  mainInfo[length(mainInfo)+1]=paste("L'aereoporto con meno arrivi   :       ", riga_minima_ar_2024, "\n\n")

  if (isTRUE(verbose)){cat(mainInfo)}
  
  db<-select(object, anno, num_voli)
  new_db_vl_23<-filter(db, anno == 2023)
  new_db_vl_24<-filter(db, anno == 2024)
  result7<-new_db_vl_23 %>%
      group_by(anno) %>%
      summarise(
          num_voli_23 = sum(num_voli, na.rm = TRUE)
      )
  
  result8<-new_db_vl_24 %>%
    group_by(anno) %>%
    summarise(
      num_voli_24 = sum(num_voli, na.rm = TRUE)
    )
 # print(result7)
  
  mainInfo= toupper("Media dei voli per anno: \n")
  mainInfo[length(mainInfo)+1]=paste("      ",result7[1,1], "                 ", result7[1,2]  , "\n")
  mainInfo[length(mainInfo)+1]=paste("      ",result8[1,1], "                 ", result8[1,2]  , "\n\n")
  
  if (isTRUE(verbose)){cat(mainInfo)}
  
  db<-select(object, paese, num_voli)
  
  result9<- db %>%
    group_by(paese) %>%
    summarise(
      n_voli = sum(num_voli, na.rm = TRUE), mean_voli = format(sum(num_voli, na.rm = TRUE)/length(num_voli), digits= 8)
    )
  
  mainInfo= toupper("Media dei voli per paese: \n")
  if (isTRUE(verbose)){cat(mainInfo)}
  names(result9)=c("Paesi", "Numero Voli", "Media Numero Voli")
  
  if (isTRUE(verbose)){print(n = 100, result9)}
   
  summaryresults=list(MainInformation=mainInfo)
   
  invisible(summaryresults)
  
}

