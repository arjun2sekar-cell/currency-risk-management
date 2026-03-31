#VaR and ES

#Empirical

thresholds <- c(0.9, 0.95, 0.99)

VaR_unhedged <- quantile(losses_unhedged, probs = thresholds)
VaR_hedged <- quantile(loss_hedged, probs = thresholds)

ES_unhedged <- c()
ES_hedged <- c()

for (i in seq_along(VaR_unhedged)){
  
  ES_1 <- mean(losses_unhedged[losses_unhedged >= as.numeric(VaR_unhedged[i])])
  ES_2 <- mean(loss_hedged[loss_hedged >= as.numeric(VaR_hedged[i])])
  
  ES_unhedged <- append(ES_unhedged, ES_1)
  ES_hedged <- append(ES_hedged, ES_2)
}

VaR_unhedged
ES_unhedged

VaR_hedged
ES_hedged




#Fit pareto

thresholds_pareto <- c(0.75, 0.9, 0.95, 0.99)


fit_pareto <- function(dist, q){
  
  quan <- as.numeric(quantile(losses_unhedged, probs = q))
  
  exceed <- dist[dist >= quan] - quan
  
  pareto_fit <- gpd(exceed, threshold = 0)
  
  return(c(pareto_fit$par.ests, pareto_fit$n))
}

fit_pareto(losses_unhedged, 0.9)
fit_pareto(loss_hedged, 0.9)




#Pareto VaR and ES

pareto_VaR <- function(alpha, dist){
  
  my_pareto <- fit_pareto(dist, alpha)
  
  psi <- as.numeric(my_pareto[1])
  beta <- as.numeric(my_pareto[2])
  u <- as.numeric(quantile(dist, probs = alpha, type = 1))
  F_inverse <- my_pareto[3]/length(dist)
  
  var <- u + (beta/psi) * ( ((1 - alpha)/F_inverse)^(-psi) - 1)
  
  return(var)
}


pareto_ES <- function(alpha, dist){
  
  my_pareto <- fit_pareto(dist, alpha)
  
  psi <- as.numeric(my_pareto[1])
  beta <- as.numeric(my_pareto[2])
  u <- as.numeric(quantile(dist, probs = alpha, type = 1))
  F_inverse <- my_pareto[3]/length(dist)
  
  VaR_alpha <- u + (beta/psi) * ( ((1 - alpha)/F_inverse)^(-psi) - 1)
  
  ES <- (VaR_alpha + beta - (psi * u))/(1 -psi)
  
  return(ES)
}


pareto_VaR(0.9, losses_unhedged)
pareto_ES(0.9, losses_unhedged)


pareto_VaR(0.9, loss_hedged)
pareto_ES(0.9, loss_hedged)
