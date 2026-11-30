norm.test <- function(x, alpha = 0.05){
  if(length(x) <= 5000 & length(x) >= 3){
    p.value <- shapiro.test(x)$p.value
  }else if(length(x) > 5000){
    p.value <- ks.test(x = x,"pnorm",mean(x),sd(x))$p.value
  }else{
    p.value <- 1
    print("There is not enough data to apply the normality test; by default, distribution = 'normal'.")
  }
  
  if(p.value > alpha){
    return("normal")
  }else{
    return("kernel")
  }
}
