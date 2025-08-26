set.seed(123) 

datos <- data.frame(
  var1 = rnorm(100, mean = 50, sd = 10),   
  var2 = rnorm(100, mean = 200, sd = 40),  
  var3 = rpois(100, lambda = 30),          
  var4 = runif(100, min = 10, max = 100), 
  var5 = rexp(100, rate = 0.05),           
  var6 = rbinom(100, size = 100, prob = 0.3) 
)

head(datos) 

coef_variacion <- function(x) {
  if(mean(x) == 0) return(NA)
  (sd(x) / mean(x)) * 100
}

cv_resultados <- sapply(datos, coef_variacion)

cv_resultados

library(ggplot2)

cv_df <- data.frame(
  Variable = names(cv_resultados),
  CV = cv_resultados
)

ggplot(cv_df, aes(x = Variable, y = CV, fill = Variable)) +
  geom_bar(stat = "identity") +
  theme_minimal() +
  labs(title = "Coeficiente de Variación por Variable",
       y = "CV (%)",
       x = "Variable")

