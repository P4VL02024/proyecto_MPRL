#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| message: false
#| warning: false
library(GLMsData)
library(ggplot2)
library(GGally)
library(corrplot)
library(lmtest)
library(car)

data("fishfood", package = "GLMsData")

anyNA(fishfood)
colSums(is.na(fishfood))
sum(is.na(fishfood))

summary(fishfood)

#
#
#
#
#
#
#
#
#
#| message: false
#| fig-width: 8
#| fig-height: 7
#| out-width: "95%"
library(GGally)
library(ggplot2)
library(corrplot)
library(lmtest)
library(GLMsData)


library(corrplot)

datos_num <- fishfood[sapply(fishfood, is.numeric)]
matriz_cor <- round(cor(datos_num, use = "complete.obs"), 2)
print(matriz_cor)



corrplot(
  matriz_cor,
  method = "color",      
  addCoef.col = "black", 
  number.cex = 0.8,      
  tl.col = "black"           
)


#
#
#
#| label: fig-matriz-dispersion
#| fig-cap: "Matriz de dispersión y correlaciones de Pearson"
#| fig-width: 10
#| fig-height: 9
#| out-width: "100%"

library(GGally)
library(ggplot2)

pairs(datos_num, 
      main = "Matriz de Dispersión", 
      pch = 19, 
      col = rgb(0, 0, 1, 0.5)) 

#
#
#
#
#
fishfood[which.max(fishfood$MaxWt), ]
#
#
#
#
#
#
#
#
#
#
#
#
#| fig-width: 10
#| fig-height: 9
#| out-width: "100%"

modelo_base <- lm(
  FoodCon ~ MaxWt + Temp + AR + Food,
  data = fishfood
)

summary(modelo_base)
confint(modelo_base)

# Diagnóstico de residuales
par(mfrow = c(2, 2))
plot(modelo_base)
par(mfrow = c(1, 1))

# Pruebas de supuestos
shapiro.test(residuals(modelo_base))
lmtest::bptest(modelo_base)
car::vif(modelo_base)
#
#
#
#
#
#
#
#
#
#
#
#
#
#| fig-width: 10
#| fig-height: 9
#| out-width: "100%"

modelo_log <- lm(log10(FoodCon) ~ log10(MaxWt) + Temp + log10(AR) + Food, data = fishfood)
summary(modelo_log)

par(mfrow = c(2, 2))
plot(modelo_log)
par(mfrow = c(1, 1))

mean(residuals(modelo_log))
shapiro.test(residuals(modelo_log))
lmtest::bptest(modelo_log)
car::vif(modelo_log)


```
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: glm.ajustar
#| include: FALSE

library(multcomp)
library(DHARMa)

modelo.glm <- glm(
  FoodCon ~ log10(MaxWt) +
  Temp + log10(AR) + Food,
  data = fishfood,
  family = Gamma(link = "log")
)

#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: glm.summary
#| echo: FALSE
summary(modelo.glm)
#
#
#
#
#
#
#
#| label: gl.verificacion
#| echo: FALSE

glm.res <- simulateResiduals(modelo.glm)

plot(glm.res)

#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: glm.linealidad
#| output: FALSE

glm.test1 <- glht(
  modelo.glm,
  linfct = cbind(0,diag(rep(1,times = 4))),
  rhs = c(0,0,0,0)
)

glm.test2 <- glht(
  modelo.glm,
  linfct = diag(rep(1,times = 5))
)

glm.test1.p.value <- as.numeric(
    summary(glm.test1, test=Ftest())$test$pvalue
  )

glm.confint <- confint(glm.test2, level = 0.95)

#
#
#
#
#
#
#| label: glm.confint
#| echo: FALSE
#| warning: FALSE
#| message: FALSE

library(kableExtra)
library(purrr)

intervalos.confianza <- glm.confint$confint
rownames(intervalos.confianza) <- map(
  colnames(modelo.glm$model),
  function(x){paste(r"(\texttt{)",x,"}")}
)
colnames(intervalos.confianza) <- c(
  "\\textbf{Estimado}",
  "\\textbf{Límite inferior}",
  "\\textbf{Límite superior}"
)

intervalos.confianza %>% kable(format = "pandoc", booktabs = TRUE)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: glm.firstAIC
#| echo: FALSE

modelos.AIC1 <- matrix(c(
  AIC(modelo.glm), AIC(modelo_log)
), nrow = 1)

colnames(modelos.AIC1) <- c(
  "\\textbf{Modelo GLM}",
  "\\text{Modelo lineal múltiple}"
)

modelos.AIC1 %>% kable(booktabs = TRUE, format = "pandoc")
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: AIC.corregido
#| echo: FALSE

n <- nrow(fishfood)

logLik(modelo_log) - n *log(log(10))

#
#
#
#
#
#
#
#
#
#
#
