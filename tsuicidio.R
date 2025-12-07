rm(list=ls())

##################################### librerias necesarias

library(officer)        # para guardar las tablas en formato word
library(flextable)      # para guardar las tablas en formato word
source("funcion.txt")   # para guardar las tablas en formato word
library(multiColl)      # para el análisis de multicolinealidad
source("funciones.txt") # para aplicar el alzado
library(stargazer)      # para la presentación de resultados
library(xtable)         # para guardar las tablas en formato LaTeX

##################################### lectura de datos

datos = read.table("tsuicidio.csv", header=T, sep=";") # 17 comunidades autónomas + ciudades autónomas para el año 2022
  Y = as.matrix(datos[,2])    # variable dependiente
  X = as.matrix(datos[,3:5])  # variables independientes

  # variable dependiente
    ts = Y # tasa de suicidio
    
  # variables independientes
    tp = X[,1]              # tasa de paro (igual a 1 si es superior a la media nacional)
    mujeres = X[,3]         # porcentaje de población femenina
    tp_mujeres = tp*mujeres # interacción: tp x mujeres

tabla_datos = data.frame(ts, tp, mujeres, tp_mujeres)
  tabla_datos
  guardar_word(tabla_datos, leyenda="Tabla 1: Observaciones del modelo econométrico", nombre ="01 datos del modelo.docx")
  print(xtable(tabla_datos), file = "01 datos del modelo.tex")

##################################### estimación del modelo por MCO

reg_mco = lm(ts~tp+mujeres+tp_mujeres)  # MCO
  summary(reg_mco)

  sigma2 = summary(reg_mco)[[6]]^2        # estimación de la varianza de la perturbación aleatoria (la necesito en un futuro)
  beta = reg_mco$coefficients             # estimación de los coeficientes (los necesito en un futuro)

## análisis de la multicolinealidad

X = model.matrix(reg_mco)
  
  CVs(X)                        # coeficientes de variación: no esencial preocupante en la segunda variable (porcentaje de mujeres)
  RdetR(X)                      # matriz de correlaciones de las variables independientes y su determinante: esencial preocupante
                                # ojito que en X hay una variable binaria: no usar el RdetR en este contexto
  VIF(X, dummy=TRUE, pos=2)     # factor de inflación de la varianza: esencial preocupante
    VIF(X)                      # ojito que en X hay una variable binaria: no usar el VIF en este contexto
  CNs(X)                        # número de condición con y sin término constante
  CNs(X[,-4])                   # número de condición con y sin término constante quitando la interacción: no esencial preocupante
  CNs(X[,-3])                   # número de condición con y sin término constante quitando mejeres: esencial preocupante
  CNs(X[,-2])

##################################### aplicación del método de alzado alzando la interacción

var_alzada = 4 # la interacción 

# busco el landa que hace que el CN esté por debajo de 20

  tabla_landa_1 = AlzadoCN(X, var_alzada, inicio=0, salto=100, tope=1500) # calculamos el CN para distintos landas
    tabla_landa_1
    guardar_word(tabla_landa_1, leyenda="Tabla 2: Número de condición tras alzar la interacción", 
                 nombre ="02 CN tras alzar interacción.docx")
    print(xtable(tabla_landa_1), file = "02 CN tras alzar interacción.tex")
    
# mínimo al que se puede llegar alzando cada variable (primer párrafo de la página 11 del artículo https://onlinelibrary.wiley.com/doi/10.1111/insr.12575)
      
      CN(X[,-2]) # número de condición sin la tasa de paro  
      CN(X[,-3]) # número de condición sin el porcentaje de mujeres
      CN(X[,-4]) # número de condición sin el término de interacción
        # se oserva que no es factible bajar el Cn por debajo de 20 en ningún caso
      
##################################### aplicación del método de alzado alzando el porcentaje de mujeres 
                                    # considerando sólo 'tp' en la regresión auxiliar (sin la interacción)
      
  reg.aux = lm(mujeres~tp) 
  e_reg.aux = reg.aux$residuals
      
  inicio=0 
  salto=5 
  tope=100
  discretizacion = seq(inicio,tope,salto)
      
  j = 0
  cn = matrix(0, length(discretizacion), 3)
  for (landa in discretizacion) {
        j = j + 1
        Xraised1 = X                                # alzado 1 = [cte, tp, mujeres_alzada, tp x mujeres_alzada]
        Xraised2 = X                                # alzado 2 = [cte, tp, mujeres_alzada, tp x mujeres]
        Xraised1[,3] = X[,3] + landa*e_reg.aux      # alzo el porcentaje de mujeres
        Xraised1[,4] = tp*Xraised1[,3]              # uso la variable alzada anterior para calcular la interacción
        Xraised2[,3] = X[,3] + landa*e_reg.aux      # alzo el porcentaje de mujeres y la interacción la calculo con mujeres sin alzar
        cn[j,1] = landa
        cn[j,2] = CN(Xraised1)      
        cn[j,3] = CN(Xraised2)
  }
  colnames(cn) = c("landa", "NC alzado 1", "NC alzado 2")
    cn 
    guardar_word(cn, leyenda="Tabla 3: Número de condición tras alzar muejeres sin la interacción y construyendo la interacción con la variable alzada y sin alzar", 
                 nombre ="03 CN tras alzar mujeres sin interacción.docx")
    print(xtable(cn), file = "03 CN tras alzar mujeres sin interacción.tex")
    
  Xalzada = data.frame(tp, mujeres, Xraised1[,c(3,4)], Xraised2[,4])
    colnames(Xalzada) = c("tp", "mujeres", "mujeres_alzada", "tp_mujeres", "tp_mujeres_alzada")
    Xalzada
    guardar_word(Xalzada, leyenda="Tabla 4: Matriz de diseño alzada (para landa = 100) tras alzar mujeres sin la interacción y construyendo la interacción con la variable alzada y sin alzar", 
                 nombre ="04 matrices alzadas tras alzar mujeres sin interacción.docx")
    print(xtable(Xalzada), file = "04 matrices alzadas tras alzar mujeres sin interacción.tex")
    
## regresión alzada   
    
    landa_CNmenor20 = 16   # ver línea 98 del código
    
    Xraised = X
    Xraised[,3] = X[,3] + landa_CNmenor20*e_reg.aux         # alzo el porcentaje de mujeres
    Xraised[,4] = tp*Xraised[,3]                            # uso la variable alzada anterior para calcular la interacción
    
    colnames(Xraised) = c("Intercepto", "tp", "mujeres_alzada", "tp_mujeres_alzada")
    guardar_word(Xraised, leyenda="Tabla 5: Matriz de diseño alzada (para landa = 16) tras alzar mujeres sin la interacción y construyendo la interacción con la variable alzada", 
                 nombre ="05 matriz alzada tras alzar mujeres sin interacción para landa=16.docx")
    print(xtable(Xraised), file = "05 matriz alzada tras alzar mujeres sin interacción para landa=16.tex")
    
    reg_alzada = lm(Y~Xraised[,-1])                         # aplico MCO con la matriz de diseño alzada
      summary(reg_alzada)
      
      sigma2_alzada = summary(reg_alzada)[[6]]^2        # estimación de la varianza de la perturbación aleatoria (la necesito en un futuro)
      beta_alzada = reg_alzada$coefficients             # estimación de los coeficientes (los necesito en un futuro)
    
    CNs(Xraised)        # número de condición
    CVs(Xraised)        # coeficientes de variación
    CNs(Xraised[,-4])                   # número de condición con y sin término constante quitando la interacción: no esencial no preocupante
    CNs(Xraised[,-3])                   # número de condición con y sin término constante quitando mejeres: esencial no preocupante      
    CNs(Xraised[,-2])
    
##################################### aplicación del método de alzado alzando el porcentaje de mujeres 
                                    # considerando 'tp' y las interacciones en la regresión auxiliar  

  reg.aux = lm(mujeres~tp+tp_mujeres)
  e_reg.aux = reg.aux$residuals
      
  inicio=0 
  salto=1000 
  tope=10000
  discretizacion = seq(inicio,tope,salto)
      
  j = 0
  cn = matrix(0, length(discretizacion), 3)
  for (landa in discretizacion) {
        j = j + 1
        Xraised1 = X                                # alzado 1 = [cte, tp, mujeres_alzada, tp x mujeres_alzada]
        Xraised2 = X                                # alzado 2 = [cte, tp, mujeres_alzada, tp x mujeres]
        Xraised1[,3] = X[,3] + landa*e_reg.aux      # alzo el porcentaje de mujeres
        Xraised1[,4] = tp*Xraised1[,3]              # uso la variable alzada anterior para calcular la interacción
        Xraised2[,3] = X[,3] + landa*e_reg.aux      # alzo el porcentaje de mujeres y la interacción la calculo con mujeres sin alzar
        cn[j,1] = landa
        cn[j,2] = CN(Xraised1) 
        cn[j,3] = CN(Xraised2)
  }
  colnames(cn) = c("landa", "NC alzado 1", "NC alzado 2")
    cn      # salen los mismos valores a partir de las dos versiones de matrices alzadas
    guardar_word(cn, leyenda="Tabla 6: Número de condición tras alzar muejeres con la interacción y construyendo la interacción con la variable alzada y sin alzar", 
               nombre ="06 CN tras alzar mujeres con interacción.docx")
    print(xtable(cn), file = "06 CN tras alzar mujeres con interacción.tex")
    
  Xalzada = data.frame(tp, mujeres, Xraised1[,c(3,4)], Xraised2[,4])
    colnames(Xalzada) = c("tp", "mujeres", "mujeres_alzada", "tp_mujeres", "tp_mujeres_alzada")
    Xalzada
    guardar_word(Xalzada, leyenda="Tabla 7: Matriz de diseño alzada (para landa = 10000) tras alzar mujeres con la interacción y construyendo la interacción con la variable alzada y sin alzar", 
               nombre ="07 matrices alzadas tras alzar mujeres con interacción.docx")
    print(xtable(Xalzada), file = "07 matrices alzadas tras alzar mujeres con interacción.tex")
      
##################################### solución: centrar la variable que se sospecha provoca el problema
      
mujeres_c = mujeres-mean(mujeres)     # centro porcentaje de mujeres 
mean(mujeres)
tp_mujeres_c = tp*mujeres_c           # construyo la interacción con el porcentaje de mujeres centrada
    
## estimación del modelo por MCO

reg_c = lm(ts~tp+mujeres_c+tp_mujeres_c) # MCO
  summary(reg_c)
      
  sigma2_c = summary(reg_c)[[6]]^2        # estimación de la varianza de la perturbación aleatoria (la necesito en un futuro)
  beta_c = reg_c$coefficients             # estimación de los coeficientes (los necesito en un futuro)
  
## análisis de la multicolinealidad
      
X_c = model.matrix(reg_c) 
  colnames(X_c) = c("Intercepto", "tp", "mujeres_centrada", "tp_mujeres_centrada")
  guardar_word(X_c, leyenda="Tabla 8: Matriz de diseño centrada y construyendo la interacción con la variable centrada", 
             nombre ="08 matriz centrada tras centrar mujeres.docx")
  print(xtable(X_c), file = "08 matriz centrada tras centrar mujeres.tex")
      
  CVs(X_c)                        # no preocupante
  CNs(X_c)                        # número de condición con y sin término constante: no preocupante en ningún caso
  CNs(X_c[,-4])                   # número de condición con y sin término constante quitando la interacción: no esencial no preocupante
  CNs(X_c[,-3])                   # número de condición con y sin término constante quitando mejeres: esencial no preocupante      
  CNs(X_c[,-2])

##################################### presentación de resultados
  
  modelos = stargazer(reg_mco, reg_alzada, reg_c, type = "text",
            title = "Comparación de las regresiones",
            dep.var.labels = "ts",
            #covariate.labels = c("r3", "r6"),
            omit.stat = c("ser"), out="09 resumen de modelos ajustados.html")
  
    stargazer(modelos, type = "latex", out = "09 resumen de modelos ajustados.tex")
    guardar_word(modelos, leyenda="Tabla 9: Resumen de modelos ajustados", 
               nombre ="09 resumen de modelos ajustados.docx")
    # print(xtable(modelos), file = "09 resumen de modelos ajustados.tex") # da fallo
        
  MSEridge(X, sigma2, beta, 0)                      # error cuadrático medio MCO
  MSEridge(Xraised, sigma2_alzada, beta_alzada, 0)  # error cuadrático medio alzada
  MSEridge(X_c, sigma2_c, beta_c, 0)                # error cuadrático medio centrada
  
  # correlaciones de las variables independientes con la dependiente (signos esperados)
  
    cor(Y, X[,-1])     # ojito que en X hay una variable (tp) binaria
      cor.test(Y, X[,3])
      cor.test(Y, X[,4])
    cor(Y, Xraised[,-1])   # ojito que en X_c hay una variable (tp) binaria
      cor.test(Y, Xraised[,3])
      cor.test(Y, Xraised[,4])
    cor(Y, X_c[,-1])   # ojito que en X_c hay una variable (tp) binaria
      cor.test(Y, X_c[,3])
      cor.test(Y, X_c[,4])
    