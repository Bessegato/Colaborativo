	# --------------------------------------------------------------- #
	#	Disciplina: EST081 - Controle Estatístico de Qualidade	#
	#											#
	#   			Avaliação de Medidas					#
	# 											#
	# 		Prof. Lupercio F. Bessegato - 2025-3			#
	# --------------------------------------------------------------- #

install.packages("IQCC")
install.packages(c("qcc", "SixSigma"))
install.packages("tidyverse")

			#  ----------------------------------------
			#	Capacidade de Medidor - 1 Operador 
			#  ----------------------------------------

medidasOp1 <- read.table("../dados/medidas_op1.txt", sep = "\t", dec = ",", 
			header = T)
dim(medidasOp1)	
head(medidasOp1)
r <- 2

Xbar <- mean(medidasOp1$Valor)
Xbar

medias <- aggregate(Valor ~ Peca, data = medidasOp1, FUN = mean)$Valor
medias

amp <- aggregate(Valor~Peca, data = medidasOp1, 
		FUN = function(x) diff(range(x)))$Valor
sigma <-  mean(amp)/IQCC::d2(r)
sigma

k <- 3
limites_Xbar <- Xbar + k*sigma/sqrt(r)*c(-1, 1)
limites_Xbar
## [1] 20.42003 24.17997


partes <- unique(medidasOp1$Peca)
fat_Xbar <- max(abs(range(medidasOp1$Valor) - Xbar))


lim_y <- Xbar + fat_Xbar * c(-1, 1)
lim_y

plot(Valor ~ Peca, data = medidasOp1, ylim = lim_y)
abline(h = limites_Xbar, lty = 2)
## [1] 14.6 30.0

points(medias ~ partes, pch = 19)
lines(medias ~ partes, lty = 2)

empates <- c(4, 14, 16, 17)
abline(v=c(4, 14), lty = 2)
text(x = empates, y = medias[empates], medias[empates], pos = 4, cex = 0.85)



limite_R <- mean(amp) + 3*IQCC::d3(r)*sigma
limite_R
fat_R <- max(amp, limite_R)

plot(amp ~ partes, pch = 19, ylim = c(0, fat_R))
lines(amp ~ partes, lty = 1)
abline(h = c(mean(amp), limite_R), lty = 2)



FORMATO WIDE - CONFERIR SLIDES
CONFERIR GRÁFIUCOS x-bAR - r
FAZER GRAFICOS COM QCC()



			#  ----------------------------------------
			#	Capacidade de Micrometro (slide 32/81)
			#  ----------------------------------------

micrometro <- read.table("../dados/micrometro_gage.txt", sep = "\t", dec = ",", 
			header = T)

dim(micrometro)
## [1] 60  4

op <- 3
r <- 2
n <- 10
head(micrometro)
##   peca leitura medida operador
## 1    1  19.982      1        1
## 2    1  19.981      2        1
## 3    2  19.994      1        1
## 4    2  19.993      2        1
## 5    3  20.223      1        1
## 6    3  20.221      2        1


micrometro[44, ] <- 19.996

micrometro

global <- mean(micrometro$leitura)
global
## [1] 20.07515

efeito.part <- with(micrometro, tapply(leitura, peca, mean)) - global
efeito.part
##           1           2           3           4           5           6 
## -0.09481667 -0.08148333  0.14635000  0.14935000 -0.05181667  0.15735000 
##           7           8           9          10 
## -0.03131667 -0.03081667 -0.06998333 -0.09281667

efeito.oper <- with(micrometro, tapply(leitura, operador, mean)) - global
efeito.oper
##       1       2       3 
##  0.0003  0.0042 -0.0045

efeito.inter <- with(micrometro, 
				tapply(leitura, list(peca, operador), mean)) - global
efeito.inter <- data.frame(efeito.inter, parte = 1:10)
dim(efeito.inter)
## [1] 10  4

names(efeito.inter) <- c(paste0('Op.', 1:3), 'Parte')
efeito.inter
##        Op.1     Op.2     Op.3 Parte
## 1  -0.09365 -0.09415 -0.09665     1
## 2  -0.08165 -0.07615 -0.08665     2
## 3   0.14685  0.14485  0.14735     3
## 4   0.15085  0.14885  0.14835     4
## 5  -0.06565 -0.04115 -0.04865     5
## 6   0.15835  0.15885  0.15485     6
## 7  -0.03215 -0.02265 -0.03915     7
## 8  -0.02565 -0.02365 -0.04315     8
## 9  -0.05915 -0.05765 -0.09315     9
## 10 -0.09515 -0.09515 -0.08815    10

inter.long <-
	reshape(efeito.inter, 
	  direction = 'long',
	  varying = list(paste0('Op.', 1:3)),
	  idvar = "Parte")#,	  va.names = "Op")
inter.long
##      Parte time     Op.1
## 1.1      1    1 -0.09365
## 2.1      2    1 -0.08165
## 3.1      3    1  0.14685
## 4.1      4    1  0.15085
## 5.1      5    1 -0.06565
## 6.1      6    1  0.15835
## 7.1      7    1 -0.03215
## 8.1      8    1 -0.02565
## 9.1      9    1 -0.05915
## 10.1    10    1 -0.09515

modelo <- model.matrix(~ peca + operador + peca*operador, data = micrometro)
modelo
model <- data.frame(Intercepto = rep(1, 60),
			  Parte = rep(1:10, each = 2, times = 3),
			  Operador = rep(1:3, each = 20),
			  OperParte = rep(1:30, each = 2))
model
table(modelo[, 4])
tab.componentes <-
	data.frame(global[model[, 'Intercepto']],
		efeito.part[model[, 'Parte']],
		efeito.oper[model[, 'Operador']],
		inter.long[model[, 'OperParte'], 'Op.1']
	)

names(tab.componentes) <- c("Global", "Parte", "Operador", "Op:Peca")
tab.componentes$Erro <- rowSums(tab.componentes[1:4]) - micrometro$leitura
tab.componentes$Valor <- micrometro$leitura
tab.componentes

colMeans(tab.componentes)
dim(micrometro)

head(micrometro)

amplitudes <- aggregate(leitura ~ peca +operador, data = micrometro, 
		FUN = function(x) diff(range(x)))

sigma.repe <- mean(aggregate(leitura ~ operador, 
		  data = amplitudes, FUN = mean)$leitura )/IQCC::d2(r)
sigma.repe
## [1] 0.003219958


R_Xgob <- diff(range(aggregate(leitura ~operador, data = micrometro, 
		   FUN = mean)$leitura))
R_Xgob
## [1] 0.0087


radicando <- max(0, ((R_Xgob/IQCC::d2(op))**2 - sigma.repe**2/(n * r)))
radicando


sigma.repro <- sqrt(radicando)
sigma.repro

sigma.med <- sqrt(sigma.repe**2 + sigma.repro**2)
sigma.med



FORMATO WIDE - CONFERIR SLIDES + ANTONIO FERNANDO


CONFERIR GRÁFIUCOS x-bAR - r
FAZER GRAFICOS COM QCC()




			#  ----------------------------------------------------
			#	Capacidade de Sistema de Medição (slide 36/81)
			#  ----------------------------------------------------

medOp3 <- read.table("../dados/medidas.txt", sep = "\t", dec = ",", 
			header = T)
n <- 20
r <- 2
op <- 3

medOp3$ID <- rep(1:60, each = 2)
medidasOp3
dim(medidasOp3)
head(medidasOp3)
table(medidasOp3)

medOp3.wide1 <- reshape(data = medOp3, 
				direction = 'wide',
	  			timevar = c('Medida'),
	  			idvar = 'ID',	  
	  			v.names = c('Valor')
)

medOp3.wide2 <- reshape(data = medOp3.wide1[-3], 
	  direction = 'wide',
	  timevar = c('Operador'),
	  idvar = 'Peca',	  
	  v.names = c('Valor.1', 'Valor.2'),
	  sep = "_"
)

medOp3.wide2

head(medOp3)


  # medias por operador
medias <- aggregate(Valor ~ Operador, data = medOp3, FUN = mean)
media
##   Operador  Valor
## 1        1 22.300
## 2        2 22.275
## 3        3 22.100
  # amplitudes
amp <- aggregate(Valor ~ Operador + Peca, data = medOp3, 
			FUN = function(x) diff(range(x)))

  # amplitudes por operador
aggregate(Valor ~ Operador, data = amp, FUN = mean)
##   Operador Valor
## 1        1  1.00
## 2        2  1.25
## 3        3  1.20

R_glob <- mean(aggregate(Valor ~ Operador, data = amp, FUN = mean)[, 2])
R_glob
## [1] 1.15


sigma.repe <- R_glob/IQCC::d2(r)
sigma.repe
## [1] 1.019161



R_Xgob <- diff(range(medias$Valor))
R_Xgob
## [1] 0.2



radicando <- max(0, ((R_Xgob/IQCC::d2(op))**2 - sigma.repe**2/(n * r)))
radicando


sigma.repro <- sqrt(radicando)
sigma.repro
## [1] 0

sigma.med <- sqrt(sigma.repe**2 + sigma.repro**2)
sigma.med
## [1] 1.019161




CONFERIR GRÁFIUCOS x-bAR - r
FAZER GRAFICOS COM QCC()


			#  ----------------------------------------------------
			#	Sistema de Medição 1 - gageaiag (slide 54/81)
			#  ----------------------------------------------------


gageaiag <- read.table("../dados/gageaiag.txt", sep = "\t", dec = ",", 
			header = T)

gageaiag$Part <- as.factor(gageaiag$Part)
n <- nlevels(gageaiag$Part)

gageaiag$Operator <- as.factor(gageaiag$Operator)
o <- nlevels(gageaiag$Operator)

r <- 2
gageaiag$Medida <- rep(1:r, n)
r <-length(unique(gageaiag$Medida))



dim(gageaiag)
head(gageaiag)
table(gageaiag[-3])

n <- 10
r <- 2
o <- 3

  # Quantidade de repeticoes por operaqdor por item
xtabs(~ Operator + Part, data = gageaiag)
##         Part
## Operator 1 2 3 4 5 6 7 8 9 10
##        1 2 2 2 2 2 2 2 2 2  2
##        2 2 2 2 2 2 2 2 2 2  2
##        3 2 2 2 2 2 2 2 2 2  2


  				# --------- Gráficos ordenados ---------




  				# --------- Método X_bar-R ---------

  	# ----- Repetibilidade -----

  # medias por operador
medias <- aggregate(Response ~ Operator, data = gageaiag, FUN = mean)
medias
##   Operator Response
## 1        1   0.8275
## 2        2   0.7675
## 3        3   0.8275

  # amplitudes
amp <- aggregate(Response ~ Operator + Part, data = gageaiag, 
			FUN = function(x) diff(range(x)))

  # amplitudes por operador
aggregate(Response ~ Operator, data = gageaiag, FUN = mean)
##   Operator Response
## 1        1   0.8275
## 2        2   0.7675
## 3        3   0.8275


R_glob <- mean(aggregate(Response ~ Operator, data = gageaiag, FUN = mean)[, 2])
R_glob
## [1] 0.8075


sigma.repe <- R_glob/IQCC::d2(r)
sigma.repe
## [1] 0.7156282

sigma.repe^2
## [1] 0.5121238


R_Xgob <- diff(range(medias$Response))
R_Xgob
## [1] 0.06



radicando <- max(0, ((R_Xgob/IQCC::d2(op))**2 - sigma.repe**2/(n * r)))
radicando


sigma.repro <- sqrt(radicando)
sigma.repro
## [1] 0

sigma.med <- sqrt(sigma.repe**2 + sigma.repro**2)
sigma.med
## 0.7156282

sqrt(c(0.0308271, 0.0329111))


 				# --------- Método Anova ---------


  # Ajuste de modelo aos dados
ml.aiag <- lm(Response ~ Part + Operator + Part:Operator, data = gageaiag)
ml.aiag
summary(ml.aiag)
  # Quadro da Análise de Variância
anv.aiag <- anova(ml.aiag)
anv.aiag

  # Estimação dos componentes de variância.

qm <- anv.aiag[, "Mean Sq"]
names(qm) <- rownames(anv.aiag)
qm
##          Part      Operator Part:Operator     Residuals 
##    0.228745370   0.024000000   0.005759259   0.001291667
head(gageaiag)
  # Número de repetições, operadores e itens.
r <-length(unique(gageaiag$Medida))
o <- nlevels(gageaiag$Operator)
n <- nlevels(gageaiag$Part)
r; o; n

sigma_e <- qm["Residuals"]
sigma_po <-(qm["Part:Operator"] - qm["Residuals"])/r
sigma_o <-(qm["Operator"] - qm["Part:Operator"])/(n*r)
sigma_p <-(qm["Part"] - qm["Part:Operator"])/(o*r)

  # Componentes de variância
c(sigma_e, sigma_po, sigma_o, sigma_p)
##     Residuals Part:Operator      Operator          Part 
##   0.001291667   0.002233796   0.000912037   0.037164352


  # Componentes da variância do sistema de medida
sigma_repro <- sigma_o + sigma_po
sigma_repe <- sigma_e
setNames(c(sigma_repro, sigma_repe),
	   c("Var.repro", "Var.repe")
	  )
##   Var.repro    Var.repe 
##  0.003145833 0.001291667

sigma_medidor <- sigma_repro + sigma_repe
setNames(sigma_medidor, "Var.medidor")
## Var.medidor 
##   0.0044375

  # variacao total
var.total <- sigma_e + sigma_po + sigma_o + sigma_p
var.total
## 0.04160185

  # Propoção da variância devido ao sistema de medida
prop <-sigma_medidor/()
setNames(prop,"Prop. de variância")

## Prop. de variância 
##          0.1066659


  # Qte categorias

  # SD part-to-part
sd.part <- sqrt(sigma_p)
sd.part
##      Part 
## 0.1927806

  # SD R&R
sd.ReR <- sqrt(sigma_medidor)
sd.ReR
## 0.06661456

qte.cat <- sd.part/sd.ReR*1.41
qte.cat
## 4.080498


 				# --------- Anova - Pacote lme4 ---------

install.packages("lme4")
library(lme4)

  # Modelo de efeitos aleatórios com estimação REML.
ml.aiag2 <- lmer(Response ~ 
			(1 | Part) +
			(1 | Operator) + 
			(1 | Part:Operator), 
			data = gageaiag, 
			REML =TRUE
		)
  # 
summary(ml.aiag2)
## Linear mixed model fit by REML ['lmerMod']
## Formula: Response ~ (1 | Part) + (1 | Operator) + (1 | Part:Operator)
##    Data: gageaiag
## 
## REML criterion at convergence: -141.6
## 
## Scaled residuals: 
##      Min       1Q   Median       3Q      Max 
## -1.61221 -0.54789 -0.05891  0.59451  1.76713 
## 
## Random effects:
##  Groups        Name        Variance  Std.Dev.
##  Part:Operator (Intercept) 0.0022338 0.04726 
##  Part          (Intercept) 0.0371635 0.19278 
##  Operator      (Intercept) 0.0009121 0.03020 
##  Residual                  0.0012917 0.03594 
## Number of obs: 60, groups:  Part:Operator, 30; Part, 10; Operator, 3
## 
## Fixed effects:
##             Estimate Std. Error t value
## (Intercept)  0.80750    0.06416   12.59

  # Extração das variâncias dos efeitos
sigmas <-c(sapply(VarCorr(ml.aiag2), "[[", 1),
			Residuos = attr(VarCorr(ml.aiag2), "sc")^2
		)
sigmas

str(VarCorr(ml.aiag2))


  # Cálculo da proporção da variância
(sigmas["Part:Operator"] + 
 sigmas["Operator"] + 
 sigmas["Residuos"])/sum(sigmas)
##     0.1066691






 				# --------- Anova - Pacote SixSigma ---------

install.packages("SixSigma")
help(package = "SixSigma")

anv <- SixSigma::ss.rr(var = Response, 
				part = Part, 
				appr = Operator,
				data = gageaiag
				)


## Complete model (with interaction):
## 
##               Df Sum Sq Mean Sq F value   Pr(>F)
## Part           9 2.0587 0.22875  39.718 4.65e-10
## Operator       2 0.0480 0.02400   4.167 0.032564
## Part:Operator 18 0.1037 0.00576   4.459 0.000156
## Repeatability 30 0.0388 0.00129                 
## Total         59 2.2491                         
## 
## alpha for removing interaction: 0.05 
## 
## Gage R&R
## 
##                       VarComp %Contrib
## Total Gage R&R    0.004437500    10.67
##   Repeatability   0.001291667     3.10
##   Reproducibility 0.003145833     7.56
##     Operator      0.000912037     2.19
## Part:Operator     0.002233796     5.37
## Part-To-Part      0.037164352    89.33
## Total Variation   0.041601852   100.00
## 
##                       StdDev  StudyVar %StudyVar
## Total Gage R&R    0.06661456 0.3996874     32.66
##   Repeatability   0.03593976 0.2156386     17.62
##   Reproducibility 0.05608773 0.3365264     27.50
##     Operator      0.03019995 0.1811997     14.81
## Part:Operator     0.04726305 0.2835783     23.17
## Part-To-Part      0.19278058 1.1566835     94.52
## Total Variation   0.20396532 1.2237919    100.00
## 
## Number of Distinct Categories = 4 

  # Quadro ANOVA do modelo reduzido
anv$anovaRed
## NULL
## anovaRed 	
## The ANOVA table of the reduced model (without interaction, 
## 	only if interaction not significant)

str(anv)

  # Quadro com os componentes de variância
anv$varComp
##                       VarComp %Contrib
## Total Gage R&R    0.004437500    10.67
##   Repeatability   0.001291667     3.10
##   Reproducibility 0.003145833     7.56
##     Operator      0.000912037     2.19
## Part:Operator     0.002233796     5.37
## Part-To-Part      0.037164352    89.33
## Total Variation   0.041601852   100.00


CÁLCULO MÉTODO X-BAR-R
ANOVA SEM INTERAÇÃO
FAZER EXEMPLO COM INTERAÇÃO NÃO SIGNIFICATIVA
CONFERIR GRÁFIUCOS x-bAR - r
FAZER GRAFICOS COM QCC() + Gráficos auxiliares
GRÁFICOS PEÇAS ORDENADAS PELO VALOR MÉDIO
GRÁFICOS SAÍDA MINITAB


			#  ----------------------------------------------------
			#	Sistema de Medição 2 - gage2 (slide 61/81)
			#  ----------------------------------------------------


gage2 <- read.table("../dados/gage2.txt", sep = "\t", dec = ",", 
			header = T)
dim(gage2)
head(gage2)

FORMATO WIDE - CONFERIR SLIDES
CONFERIR GRÁFIUCOS x-bAR - r
FAZER GRAFICOS COM QCC() + Gráficos auxiliares
ANOVA



			#  ----------------------------------------------------
			#	Sistema de Medição 3 - gagenest (slide 67/81)
			#  ----------------------------------------------------


gagenest <- read.table("../dados/gagenest.txt", sep = "\t", dec = ",", 
			header = T)
dim(gagenest)
head(gagenest)

FORMATO WIDE - CONFERIR SLIDES
CONFERIR GRÁFIUCOS x-bAR - r
FAZER GRAFICOS COM QCC() + Gráficos auxiliares
ANOVA



			#  ----------------------------------------------------
			#	Linearidade e viés - gagelin (slide 77/81)
			#  ----------------------------------------------------

install.packages("qualityTools")
library(qualityTools)
help(package = "qualityTools")
gagelin <- read.table("../dados/gagelin.txt", sep = "\t", dec = ",", 
			header = T)
dim(gagelin)
head(gagelin)

desvio <- 14.1941


gagelin$Vies <- gagelin$Response - gagelin$Master
plot(Vies ~ Master, data = gagelin)

ml.gagelin <- lm(Vies ~ Master, data = gagelin)
ml.gagelin
## Call:
## lm(formula = Vies ~ Master, data = gagelin)
## 
## Coefficients:
## (Intercept)       Master  
##      0.7367      -0.1317 

inclinacao <- ml.gagelin$coefficients[2]
inclinacao
## -0.1316667

  # reta de regressão
abline(ml.gagelin)

  # banda de 95% de confiança

summary(ml.gagelin)
## lm(formula = Vies ~ Master, data = gagelin)
## 
## Residuals:
##      Min       1Q   Median       3Q      Max 
## -0.41000 -0.12000  0.01667  0.11667  0.89000 
## 
## Coefficients:
##             Estimate Std. Error t value Pr(>|t|)    
## (Intercept)  0.73667    0.07252   10.16 1.73e-14 ***
## Master      -0.13167    0.01093  -12.04  < 2e-16 ***
## Residual standard error: 0.2395 on 58 degrees of freedom
## Multiple R-squared:  0.7143,    Adjusted R-squared:  0.7094 
## F-statistic:   145 on 1 and 58 DF,  p-value: < 2.2e-16



  # linearidade
linearidade <- inclinacao * desvio
linearidade
## -1.86889

  # % em relação à variabilidade do processo
inclinacao*100
## -13.16667

  # viés médio
mean(gagelin$Vies)
## [1] -0.05333333

  # desvio padrão viés
sd(gagelin$Vies
)## 0.4443493

  # % víes em relação à variação do processo
mean(gagelin$Vies)/desvio*100
## [1] -0.375743


  # viés médio por padrão
medias.vies <- with(gagelin, tapply(Vies, INDEX = Master, FUN = mean))
medias.vies
##         2          4          6          8         10 
## 0.4916667  0.1250000  0.0250000 -0.2916667 -0.6166667



  % % vies em relação à variacao do processo
medias.vies/desvio*100
##         2          4          6          8         10 
## 3.4638805  0.8806476  0.1761295 -2.0548444 -4.3445281

t.test(gagelin$Vies)
##         One Sample t-test
## t = -0.92971, df = 59, p-value = 0.3563
## alternative hypothesis: true mean is not equal to 0
## 95 percent confidence interval:
## -0.16812094  0.06145427

with(gagelin, t.test(Vies[Master == 2]))
##         One Sample t-test
## t = 13.734, df = 11, p-value = 2.872e-08
## 95 percent confidence interval:
## 0.4128737 0.5704597
## sample estimates:
## mean of x 
## 0.4916667

with(gagelin,
sapply(c(2, 4, 6, 8, 10), function(x) t.test(Vies[Master == x])$p.value)
)
## [1] 2.872333e-08 3.539913e-01 6.671307e-01 6.419481e-07 1.554445e-08


TRAÇAR BANDA DE 95% DE CONFIANÇA
CONFERIR GRÁFICOS AUXILIARES
FAZER GRAFICOS COM QCC() + Gráficos auxiliares
MODELO LINEAR
CONFERIR P-VALORES DA MÉDIA GLOBAL
