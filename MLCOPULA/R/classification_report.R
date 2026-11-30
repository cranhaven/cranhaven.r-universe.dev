#classification_report <- function(y_true,y_pred){
#  tabla <- table(y_true,y_pred)
#  acc <- sum(diag(tabla))/length(y_true)
# prec <- diag(tabla)/apply(tabla,2,sum)#Precicion
#  recall <- diag(tabla)/apply(tabla,1,sum)#Recall 
#  f1_score <- 2 * (prec * recall)/(prec + recall)
#  metrics <- data.frame(prec,recall,f1_score)
#  colnames(metrics) <- c("precision","recall","f1-score")
#  mi <- mi_report(theta = aux_mi_report(y_true,y_pred))
#  return(list(metrics = metrics, confusion_matrix = tabla,
#              accuracy = acc, mutual_information = mi))
#}

classification_report <- function(y_true, y_pred) {
  y_true <- as.vector(y_true)
  classes <- sort(unique(c(y_true, y_pred)))
  
  y_true <- factor(y_true, levels = classes)
  y_pred <- factor(y_pred, levels = classes)
  
  tabla <- table(y_true, y_pred)
  
  acc <- sum(diag(tabla)) / sum(tabla)
  
  precision <- diag(tabla) / colSums(tabla)
  recall    <- diag(tabla) / rowSums(tabla)
  
  f1_score <- 2 * precision * recall / (precision + recall)
  
  #precision[is.nan(precision)] <- 0
  #f1_score[is.nan(f1_score)]   <- 0
  
  
  metrics <- data.frame(
    precision = precision,
    recall    = recall,
    `f1-score` = f1_score,
    row.names = classes
  )
  metrics[is.na(metrics)] <- 0
  mi <- mi_report(theta = aux_mi_report(y_true, y_pred))

  
  return(list(
    metrics = metrics,
    confusion_matrix = tabla,
    accuracy = acc,
    mutual_information = mi
  ))
}


