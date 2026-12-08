#### Paquetes Necesarios
library(dplyr)
library(readxl)
library(olsrr)
library(car)
library(nortest)
library(lmtest)
library(tseries)
library(tidyverse)
library(car)
library(corrplot)
library(psych)
library(rstatix)
library(PerformanceAnalytics)

proyecto <- read_excel("C:/Users/salva/OneDrive/Desktop/Tareas virtuales F/2026/UNIVERSIDAD/CICLO 5 (2026-II)/ANÁLISIS DE REGRESIÓN/TRABAJO GRUPAL/Proyecto.xlsx")
View(proyecto)

influ = function(model,typ = ""){
  print("------------------ LEVERANGE ------------------")
  hii = hatvalues(model)
  p = sum(hii)
  n = nrow(model.frame(model))
  c1 = which(abs(hii) > 2*p/n)
  print(c1)
  print("------------------ STANDARD ------------------")
  c2 = which(abs(rstandard(model)) > 2)
  print(c2)
  print("------------------ STUDENT ------------------")
  c3 = which(abs(rstudent(model)) > 2)
  print(c3)
  print("------------------ DISTANCIA DE COOK ------------------")
  ck = cooks.distance(model)
  if (length(which(abs(ck) > 1)) == 0) {
    c4 = which(abs(ck) > qf(0.5, p, n - p))
    print(c4)
  } else {
    print("No se puede realizar el criterio.")
  }
  print("------------------ DFFITS ------------------")
  DFFITS = dffits(model)
  c5 = which(abs(DFFITS) > 2*sqrt(p/n))
  print(c5)
  print("------------------ DFBETAS ------------------")
  DFBETAS = dfbetas(model)
  bin = abs(DFBETAS[,-1]) > 2/sqrt(n)
  c6 = which(apply(bin,1,sum) > 0)
  print(c6)
  print("------------------ COVRATIO ------------------")
  cvr = covratio(model)
  c7 = which(cvr > 1+3*p/n | cvr < 1-3*p/n)
  print(c7)
  
  if (typ == "Leverange")
  {
    return(c1)
  } else if (typ == "Standard"){
    return(c2)
  } else if (typ == "Student"){
    return(c3)
  } else if (typ == "DistanceCook"){
    return(c4)
  } else if (typ == "DFFITS"){
    return(c5)
  } else if (typ == "DFBETAS"){
    return(c6)
  } else if (typ == "COVRATIO"){
    return(c7)
  }
}

supmodelo = function(model){
  print("------------------ NORMALIDAD ------------------")
  print(shapiro.test(model$residuals))
  print(ad.test(model$residuals))
  print("------------------ HOMOCEDASTICIDAD ------------------")
  print(bptest(model))
  print("------------------ INDEPENDENCIA ------------------")
  print(dwtest(model, alternative = "t"))
  print(runs.test(as.factor(model$residuals > 0)))
}

evmodelo = function (model, datacomp){
  print(paste0("R^2: ", round(summary(model)$r.sq*100,4) ,"%"))
  print(paste0("R^2_adj: ", round(summary(model)$adj.r*100,4) ,"%"))
  print(paste0("R^2_pred: ", round(ols_pred_rsq(model)*100,4) ,"%"))
  print(paste0("RSE: ", round(summary(model)$sigma,4)))
  print(paste0("CP Mallows: ", round(ols_mallows_cp(model, fullmodel = lm(SEC ~ Bond + Alimentación + Sólidos + Presión + Tamaño + Velocidad + Lubricante + Tipo_Mineral + Turno + Estado, data = datacomp)),4)))
  print(paste0("SP Hockings: ", round(ols_hsp(model),4)))
  print(paste0("AIC: ", round(ols_aic(model),4)))
  print(paste0("FPE: ", round(ols_fpe(model),4)))
  print(paste0("RMSE: ", round(sqrt(mean(residuals(model)^2)),4)))
}

subconj = function(resul) {
  nomb = c("adjR", "predRsq", "RMSE", "CP", "AIC", "Información Bayesiana", "SBC", "MSEP", "FPE", "AMEMIYA", "SP DE Hockings")
  print(paste0(nomb[1],": Modelo ", which.max(resul$result[,5])))
  print(paste0(nomb[2],": Modelo ", which.max(resul$result[,7])))
  print(paste0(nomb[3],": Modelo ", which.min(resul$result[,6])))
  for (i in 1:8){
    print(paste0(nomb[i+3],": Modelo ", which.min(resul$result[,i+7])))
  }
}

#1.------------ LIMPIEZA Y ANÁLISIS DESCRIPTIVO ------------

### FILTRANDO DATOS ###
#Durante la fase del análisis exploratorio y depuración de los datos, se identificaron 
#42 registros cuyo Consumo Energético Específico (SEC) presentaba valores iguales o 
#menores a cero. Desde el punto de vista físico y operativo, es imposible que las 
#máquinas (como los molinos o celdas de flotación) registren un consumo energético nulo
#o negativo mientras procesan mineral. Estas observaciones fueron catalogadas como lecturas
#fuera de rango o ruido instrumental, un fenómeno consistente con las fluctuaciones bruscas
#de la operación diaria derivadas de paradas no programadas o fallas temporales en el 
#sistema de monitoreo IoT. Para garantizar la validez matemática del modelo de regresión
#y evitar estimadores sesgados, se aplicó un filtro restrictivo ($SEC > 0$), descartando
#estas anomalías y conservando un conjunto final de 1,158 observaciones válidas para el 
#modelamiento.


Datos <- proyecto |> filter(SEC > 0)
n = nrow(Datos)
View(Datos)

### DECLARANDO VARIABLES CUALITATIVAS (DUMMIES)

Datos$Tipo_Mineral <- factor(Datos$Tipo_Mineral, levels = c('Escanio','Porfidico','Cuarcita'))
Datos$Turno <- factor(Datos$Turno, levels = c('Manana','Tarde','Noche'))
Datos$Estado <- factor(Datos$Estado, levels = c('Nuevo','Medio','Desgastado','Critico'))

### GRÁFICOS DE CORRELACIONES SOLO PARA VARIABLES CUALITATIVAS

vars_cuantitativas <- Datos[, c("SEC", "Bond", "Alimentación", 
                                "Sólidos", "Presión", "Tamaño", 
                                "Velocidad", "Lubricante")]

matriz_corr <- cor(vars_cuantitativas)
print(round(matriz_corr, 3))


chart.Correlation(vars_cuantitativas, histogram=TRUE)


r<-cor(vars_cuantitativas)
corrplot(r,method = "number")




#2.------------ COMPROBACIÓN DE DATOS ATÍPICOS ------------

###Estimación del modelo con todas la variables
modelo1 <- lm(SEC~., data = Datos)
summary(modelo1)

#ANOVA
anova(modelo1)

#SUPUESTOS
supmodelo(modelo1)

#MÉTRICAS
evmodelo(modelo1, Datos)

plot(modelo1)
#Residuos Estandarizados
cs = influ(modelo1, "Standard")
cs

ols_plot_resid_stand(modelo1)

#Residuos Estudentizados
ce = influ(modelo1, "Student")
ce

#DFFITS
cf = influ(modelo1, "DFFITS")
cf


#DFBETAS  # establecer un criterio en grupo para las evaluaciones: = 0 
cb = influ(modelo1, "DFBETAS")
cb

#COVRATIO
co<-influ(modelo1, "COVRATIO")
co


#### INTERSECTANDO 
primer <- intersect(cs,ce)
segundo <- intersect(primer,cf)
tercer <- intersect(segundo,cb)
cuarto <- intersect(tercer,co)
cuarto

# Después de evaluar diferentes criterios, se detectaron 13 observaciones atípicas
datos <-Datos[-c(116,118,182,218,451,476,576,728,828,974,981,1076,1128),]

modelo2 <-lm(SEC~.,data = datos)
summary(modelo2)

supmodelo(modelo2)

evmodelo(modelo2, datos)


#3.------------ SELECCIÓN DE VARIABLES ------------

#### Método Anidado
names(datos)
modelo_s1 <- lm(SEC~.-Bond, data = datos)
anova(modelo_s1,modelo2)#

modelo_s2 <- lm(SEC~.-Alimentación, data = datos)
anova(modelo_s2,modelo2)#

modelo_s3 <- lm(SEC~.-Sólidos, data = datos)
anova(modelo_s3,modelo2)#

modelo_s4 <- lm(SEC~.-Presión, data = datos)
anova(modelo_s4,modelo2)

modelo_s5 <- lm(SEC~.-Tamaño, data = datos)
anova(modelo_s5,modelo2)#

modelo_s6 <- lm(SEC~.-Velocidad, data = datos)
anova(modelo_s6,modelo2) #

modelo_s7 <- lm(SEC~.-Lubricante, data = datos)
anova(modelo_s7,modelo2) 

modelo_s8 <- lm(SEC~.-Tipo_Mineral, data = datos)
anova(modelo_s8,modelo2) #

modelo_s9 <- lm(SEC~.-Turno, data = datos)
anova(modelo_s9,modelo2) 

modelo_s10 <- lm(SEC~.-Estado, data = datos)
anova(modelo_s10,modelo2) #

#Con el metodo anidado las variables seleccionadas son:
#Bond, Alimentación, Sólidos, Tamaño, Velocidad, Tipo_Mineral, Estado

modelo3 <- lm(SEC ~ Bond + Alimentación + Sólidos+ 
                Tamaño + Velocidad + Tipo_Mineral + Estado, data = datos) ###################################################################
summary(modelo3)

### Selección de variables con el método de los mejores subconjuntos

res <- ols_step_all_possible(modelo2)
res$result

names(res$result)

subconj(res)

#Con el R^2 ajustado
which.max(res$result[,5])
res$result[1023,c(3,5)]

#Con el R^2 de predicción
which.max(res$result[,7])
res$result[848,c(3,7)]

#Con el RMSE
which.min(res$result[,6])
res$result[1023,c(3,6)]

# Con el CP
which.min(res$result[,8])
res$result[848,c(3,8)]

#Con el AIC
which.min(res$result[,9])
res$result[968,c(3,9)]

#Con el SBIC
which.min(res$result[,10])
res$result[968,c(3,10)]

#Con el SBC
which.min(res$result[,11])
res$result[848,c(3,11)]

#Con el MSEP
which.min(res$result[,12])
res$result[1023,c(3,12)]

#Con el FPE
which.min(res$result[,13])
res$result[968,c(3,13)]

#Con el APC
which.min(res$result[,14])
res$result[968,c(3,14)]

#Con el HSP
which.min(res$result[,15])
res$result[968,c(3,15)]

#Conclusión:
#Se llegan a 3 modelos candidatos

modelo848 = modelo3 #Sale el mismo modelo anidado
modelo1023 = lm(SEC~., data = datos)
modelo968 = lm(SEC ~ Bond + Alimentación + Sólidos + Tamaño + Velocidad + Tipo_Mineral + Turno + Estado, data = datos)


### Comparando todos los modelos

evmodelo(modelo848, datos)
evmodelo(modelo1023, datos)
evmodelo(modelo968, datos)


## Comprobación de adecuación y supuestos

## Normalidad
hist(modelo848$residuals) # histograma, poligonos
hist(modelo1023$residuals)
hist(modelo968$residuals)

supmodelo(modelo848)
supmodelo(modelo1023)
supmodelo(modelo968)




#4.------------ VALIDACIÓN CRUZADA ------------
#Compararemos los modelos 848, 968 y 1023 para elegir el mejor

##MODELO848
set.seed(235)
r<-5000
APE848<-c()
parte<-round(0.7*n)
form848 = formula(modelo848)
for(i in 1:r){
  indices<-sample(1:n,parte)
  me<-datos[indices,]
  mp<-datos[-indices,]
  modeloe<-lm(form848, data = me)
  yest<-predict(modeloe,data.frame(mp[,-1]))
  resi<-mp$SEC-yest
  APE848[i]<-sum(resi^2)/(n-parte)
}
mean(APE848)
sum(modelo848$res^2)/n

##MODELO1023
set.seed(235)
r<-5000
APE1023<-c()
parte<-round(0.7*n)
form1023 = formula(modelo1023)
for(i in 1:r){
  indices<-sample(1:n,parte)
  me<-datos[indices,]
  mp<-datos[-indices,]
  modeloe<-lm(form1023, data = me)
  yest<-predict(modeloe,data.frame(mp[,-1]))
  resi<-mp$SEC-yest
  APE1023[i]<-sum(resi^2)/(n-parte)
}
mean(APE1023)
sum(modelo1023$res^2)/n

##MODELO968
set.seed(235)
r<-5000
APE968<-c()
parte<-round(0.7*n)
form968 = formula(modelo968)
for(i in 1:r){
  indices<-sample(1:n,parte)
  me<-datos[indices,]
  mp<-datos[-indices,]
  modeloe<-lm(form968, data = me)
  yest<-predict(modeloe,data.frame(mp[,-1]))
  resi<-mp$SEC-yest
  APE968[i]<-sum(resi^2)/(n-parte)
}
mean(APE968)
sum(modelo968$res^2)/n


mean(APE848)
sum(modelo848$res^2)/n
mean(APE1023) #2
sum(modelo1023$res^2)/n
mean(APE968)
sum(modelo968$res^2)/n


#MEJOR MODELO: 848

#5.------------ MULTICOLINEALIDAD ------------
vif(modelo848)

X = as.matrix(model.frame(modelo848)[,-c(1,7,8)])
X

r = cor(X)
r

corrplot(corr = r)
corrplot(corr = r, method = "ellipse")
corrplot(corr = r, method = "number")

#Determinante de R
det(r)

#KMO
KMO(r = r)$MSA

#Prueba de Hipótesis 1
#H0: Las variables no presentan multicolinealidad
#H1: Las variables sí presentan multicolinealidad
cortest.bartlett(r, n = nrow(model.frame(modelo848)))

#Prueba de Hipótesis 2
#H0: La variable i y la variable j no presentan multicolinealidad
#H1: La variable i y la variable j sí presentan multicolinealidad
cor_pmat(model.frame(modelo848)[,-c(1,7,8)], method = "pearson")

#Eigensistema
V = t(X)%*%X
V
autovalores = eigen(V)$values
autovalores

###Número de condición
k1 = max(autovalores)/min(autovalores)
sqrt(k1)

##Índice de condición
k2 = max(autovalores)/autovalores
sqrt(k2)

#--- CONCLUSIÓN ---
#No hay multicolinealidad debido a las pruebas de hipótesis, el determinante de la matriz r, los
#valores VIF y una ayuda con el análisis descriptivo, criterios que podemos tomar más en cuenta a
#pesar de que el eigensistema y el índice KMO nos indiquen lo contrario.



###-----------------------------------------------------------------
##MODELO FINAL
###-----------------------------------------------------------------
modelo_final = modelo848
modelo_final
#Ecuación de regresión lineal
#\hat{Y} = -5.7732 + 0.8351*X_Bond - 0.0038*X_Alimentación - 0.1463*X_Sólidos + 0.0418*X_Tamaño +
#    0.1141*X_Velocidad + 1.7253*X_Tipo_MineralPorfidico + 3.5009*X_TipoMineralCuarcita +
#    0.7424*X_EstadoMedio + 2.0177*X_EstadoDesgastado + 4.0929*X_EstadoCritico
anova(modelo_final)
summary(modelo_final)
evmodelo(modelo_final, datos)
supmodelo(modelo_final)

predict(modelo_final, data.frame(Bond = 16.155, Alimentación = 836.615, Sólidos = 65.15, Tamaño = 55.865,
                                 Velocidad = 75, Tipo_Mineral = "Escanio", Estado = "Medio"),
        level = 0.99, interval = "predict")

predict(modelo_final, data.frame(Bond = 16.155, Alimentación = 836.615, Sólidos = 65.15, Tamaño = 55.865,
                                 Velocidad = 75, Tipo_Mineral = "Escanio", Estado = "Medio"),
        level = 0.99, interval = "confidence")


library(openxlsx)
write.xlsx(datos, file = "datos_grupo3.xlsx", overwrite = TRUE)









