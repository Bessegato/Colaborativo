	# --------------------------------------------------------------- #
	#		Disciplina: EST065 - Estatística Computacional I	#
	#											#
	#	  		Normalidade Bivariada					#
	# 											#
	# 		    Prof. Lupercio F. Bessegato - 2025-3			#
	# --------------------------------------------------------------- #


      - VÁRIOS MÉTODOS DE IMPLEMENTAÇÃO est065 E est066:
      Implementação: Distribuição Normal Multivariada, BY Prof. Wagner Hugo Bonat LEG/UFPR
      <https://leg.ufpr.br/~wagner/MCIE/Tutorial/TutorialIII.html>

  # Densidade bivariada

dN2_esc <- function(x, y, medias = c(0, 0), dp = c(1, 1), ro = 0){
	# ------  Entrada  ------
	# x: vetor bivariado
	# medias: vetor de medias
	# dp: vetor dos desvios padrão
	# ro: coeficiente de correlação
	# -----------------------------------
coordenadas <- c(x, y)
centro <- medias
escala <- dp
ze <- (coordenadas - centro)/escala
cte <- 2*pi*(1 - ro**2) * prod(escala)
densidade <- exp(-(sum(ze**2) - ro * prod(ze))/2)/cte
return(densidade)
}

dN2 <- Vectorize(dN2_esc, vectorize.args = c("x", "y"))
dN2(0, 0, dp = c(1, 1))
## [1] 0.1591549

	# Alternativa com dmvnorm{mvtnorm}
dN2.test <- function(x, y, medias = c(0, 0), dp = c(1, 1), ro = 0){ 
		miVet <- medias
		desvios <- dp
		ro <- ro
		Sigma <- diag(desvios)**2
		Sigma[2,1] <- Sigma[1, 2] <- ro * prod(desvios)
		dens <- mvtnorm::dmvnorm(cbind(x, y), mean = miVet , sigma = Sigma)
		return(dens)
}

dN2.test(0, 1, dp = c(1, 1))
## [1] 0.1591549

  			# ------ Geração do Grid das densidades ------

grid.tam <- 100
x.grid <- y.grid <- seq(-3.25, 3.25, length.out = grid.tam)


sigma1 <- 1
sigma2 <- 0.5
ro = 0.7

  # Matriz das densidades
z <- outer(x.grid, y.grid , dN2, dp = c(1, 0.5), ro = 0.7)


 
# Alternativa mais rápida -----------------------------------------

dN2_alt <- function(x, y, medias = c(0, 0), dp = c(1, 1), ro = 0) {
  z1 <- (x - medias[1]) / dp[1]
  z2 <- (y - medias[2]) / dp[2]
  cte <- 2 * pi * dp[1] * dp[2] * sqrt(1 - ro^2)
  exp(-(z1^2 - 2*ro*z1*z2 + z2^2) / (2*(1 - ro^2))) / cte
}

dN2_alt(0, 1)              
# [1] 0.09653235  (um valor)


dN2_alt(c(0,0), c(1,0))    
# [1] 0.09653235 0.15915494  (dois valores, por par)
outer(x.grid, y.grid, dN2, dp = c(1, 1))  # matriz da grade


# Gráficos em 3D ----------------------------------------------


rgl::persp3d(
  x.grid, y.grid, z,
  col      = 'lightblue',
  alpha    = 0.9,
  front    = 'lines',
  back     = 'lines',
  lit      = TRUE,
  axes     = TRUE,
  xlab     = 'x', ylab = 'y', zlab = 'Densidade',
  main     = expression(paste('Normal bivariada (', rho, ' = 0.7)'))
)


rgl::plot3d(dN2, 
		xlim = c(-3.25, 3.25), 
		ylim = c(-3.25, 3.25), 
# col = viridis::viridis_pal(option="C")
)

  # Adicionar curvas de nível projetadas no plano z = 0
ncurvas <- length(y)
ncurvas <- 10

rgl::lines3d(
  x = rep(x, each = ncurvas),
  y = rep(y, times = length(x)),
  z = rep(0, length(x) * length(y)),
  col = "grey", alpha = 0.3
)



		# ----------------------------------------------
		#		Contour Lines  - Configuração 
		# ----------------------------------------------


			# ------ Geração do Grid das densidades ------

grid.tam <- 100
x.grid <- y.grid <- seq(-3.25, 3.25, length.out = grid.tam)


sigma1 <- 1
sigma2 <- 0.5
ro = 0.7

  # Matriz das densidades
z <- outer(x.grid, y.grid , dN2, dp = c(1, 0.5), ro = 0.7)




contour(x.grid, y.grid, z, drawlabels = FALSE, 
		main = bquote(paste(sigma[1], "=", .(sigma1), ", ",
				  sigma[2], "=", .(sigma2), ", ", 
				  rho,      "=", .(ro))), cex = 0.9, font =2
	)

  # Eixos entre 0 e 1
contour(z)

   #	Controle da qte de níveis (padrão: 10)
contour(x = x.grid, y = y.grid, z = z,
        nlevels = 20) 


  # única cor
contour(z,
        col = "gray")

   # paleta de cores
cores <- hcl.colors(10, "YlOrRd")
contour(z,
        col = cores)


		# -----------------------------------------------------
		#		Sobreposição de Curvas de Nível em Plot
		# -----------------------------------------------------


	# -----   Iris  -----

x <- iris$Petal.Length
y <- iris$Petal.Width
dens <- MASS::kde2d(x, y, n = 50)


plot(x, y, pch = 19, 
	col = hcl.colors(3, "Dark 3")[as.numeric(iris$Species)])
contour(dens, lwd = 2, 
	  col = "gray",
# col = hcl.colors(10, "Spectral"),
	  add = TRUE)

		# ---- Objeto rgl --------

oIto <- palette.colors(9,
  palette = "Okabe-Ito",
  names = TRUE
)
oIto
##         black        orange       skyblue   bluishgreen        yellow 
##     "#000000"     "#E69F00"     "#56B4E9"     "#009E73"     "#F0E442" 
##          blue    vermillion reddishpurple          gray 
##     "#0072B2"     "#D55E00"     "#CC79A7"     "#999999"

cores <- oIto[c('blue', 'vermillion', 'bluishgreen')]

x <- iris$Petal.Length
y <- iris$Petal.Width
dens <- MASS::kde2d(x, y, n = 50)
z <- as.vector(unlist(dens$z))

rgl::open3d()
rgl::plot3d(
  x = x,
  y = y,
  z = z,
  col  = cores[as.numeric(iris$Species)],
  size = 1.2,
  type = "s",
  xlab = 'Comprimento', ylab = 'Largura', zlab = "densidade",
  main = "Densidade normal bivariada estimada (pontos)"
)

xlab = "Comprimento da pétala",
  ylab = "Largura da pétala"

	# -----   Faithful  -----

x <- faithful$waiting
y <- faithful$eruption
z <- MASS::kde2d(x, y, n = 50)

plot(x, y, pch = 19)

contour(z, lwd = 2, 
	  col = "gray",
# col = hcl.colors(10, "Spectral"),
	  add = TRUE)

		# ---- Objeto rgl --------

x <- faithful$waiting
y <- faithful$eruption
dens <- MASS::kde2d(x, y, n = 50)
z <- as.vector(unlist(dens$z))
str(z)
rgl::open3d()
rgl::plot3d(
  x = x,
  y = y,
  z = z,
  col  = rainbow(length(z), end = 0.7)[rank(z)],
  size = 1,
  type = "s",
  xlab = "x", ylab = "y", zlab = "densidade",
  main = "Densidade normal bivariada (pontos)"
)


		# --------------------------------------
		#		Comando filled.countour()
		# --------------------------------------


	# -----   Faithful  -----

x <- faithful$waiting
y <- faithful$eruption
z <- MASS::kde2d(x, y, n = 50)

  # Densidade estimada
filled.contour(z)

  # Especificação da qte de níveis
filled.contour(z,
               nlevels = 10)
  # Especificação de paleta de cores
filled.contour(z,
		   color.palette = terrain.colors
		   )

  # Especificação de curvas de nível e eixos
filled.contour(z, plot.axes = {
		   axis(1)
  		   axis(2)
  		   contour(z, add = TRUE, lwd = 2)
  		   }
)

contour(z, lwd = 2, 
	  col = "gray",
# col = hcl.colors(10, "Spectral"),
	  add = TRUE)





		# --------------------------------------------------
		#		Contour Lines  - Vários Configurações 
		# --------------------------------------------------

  # grid de pontos da região da densidade
grid.tam <- 100
x.grid <- y.grid <- seq(-3.25, 3.25, length.out = grid.tam)


  		# ---  9 combinações diferentes dos parâmetros:


# centroides
mi_1 <- rep(0, 9)
mi_2 <- rep(0, 9)

  # elementos matriz covariâncias
sigma_1 <- c(1, 1, 1, 1/2, 1/2, 1/2, 1, 1, 1)
sigma_2 <- c(1, 1, 1, 1, 1, 1, 1/2, 1/2, 1/2)
ro <- c(0, 0.5, 0.9, 0, 0.5, 0.9, 0, -0.5, -0.9)

  # matriz com os parâmetros
parametros <- cbind(mi_1, mi_2, sigma_1, sigma_2, ro)

  # configurações gráficas do usuário
op <- par()

  # figura com 9 configurações N2
  # pty = 's': região do gráfico quadrada
par(pty = "s", mfrow = c(3,3), mar = c(2, 0, 2, 0))


  	# ---- Construção dos gráficos de curvas de nível
for(k in 1:9){
  # centroide da distribuição
miVet <- parametros[k, 1:2] #c(mi_1[k], mi_2[k])

  # matriz de covariâncias da distribuição
desvios <- parametros[k, 3:4]
ro <- parametros[k, 5]
Sigma <- diag(parametros[k, 3:4])**2
Sigma[2,1] <- Sigma[1, 2] <- ro * prod(desvios)

  # função de densidade normal bivariada
densBiv <- function(x, y){
			mvtnorm::dmvnorm( cbind(x, y), mean = miVet , sigma = Sigma)
		}
  # z: matriz com as densidades no grid
z <- outer(x.grid, y.grid , densBiv)

    # curvas de isodensidade
contour(x.grid, y.grid, z, drawlabels=FALSE, cex = 0.9, font = 2,
		main = bquote(paste(sigma[1], " = ", .(sigma_1[k]), ", ",
				  sigma[2], " = ", .(sigma_2[k]), ", ", 
				  rho,      " = ", .(ro))) 
	)
} # Final for em k

  # reconstituição das configurações do usuário
par(op)



		# --------------------------------------
		#		Comando persp()
		# --------------------------------------



			# ------ Geração do Grid das densidades ------

grid.tam <- 100
x.grid <- y.grid <- seq(-3.25, 3.25, length.out = grid.tam)


sigma1 <- 1
sigma2 <- 0.5
ro = 0.7

  # Matriz das densidades
z <- outer(x.grid, y.grid , dN2, dp = c(1, 0.5), ro = 0.7)



  			# ------ Gráfico de superfície simples 1 ------

  # Perspectiva de superfície 3D
persp(x.grid, y.grid, z, 
	col = "lightblue", border = "black")  

  # Personalização da perspectiva:
  #	theta: rotação em torno de z (padrão: 0)
  #	phi: rotação em relação ao plano x-y (padrão: 15) 
persp(x.grid, y.grid, z, 
	col = "lightblue", border = "black", 
	theta = 60, phi = 20)

  # Dimensionando os eixoa
  #	scale = TRUE
persp(x.grid, y.grid, z, 
	col = "lightblue", border = "black", 
	scale = TRUE)

			# ------- Objeto rgl ------


rgl::surface3d(x.grid, y.grid, z, col = "steelblue", alpha = 0.8,
          xlab = "x", ylab = "y", zlab = "densidade")
rgl::aspect3d(1, 1, 0.5)   # comprime o eixo z para não "esticar" demais


		# -----------------------------------------------
		#		Combinando Visualização 2D e 3D
		# ------------------------------------------------

REVER COMANDOS - TRAVOU

library(ggplot2)
library(rgl)

# --- 2D: contornos ---
x <- seq(-4, 4, length.out = 150)
y <- seq(-4, 4, length.out = 150)
z <- outer(x, y, dN2, medias = c(0, 0), dp = c(1, 0.5), ro = 0.7)

df <- expand.grid(x = x, y = y, z = as.vector(z))

p2d <- ggplot(df, aes(x, y, z = z)) +
  geom_contour_filled(bins = 12) +
  coord_fixed() +
  theme_minimal() +
  labs(title = "Isodensidades (2D)")

print(p2d)

# --- 3D: superfície interativa ---
open3d()
persp3d(x, y, z,
        col   = "lightblue",
        alpha = 0.9,
        xlab  = "x", ylab = "y", zlab = "densidade",
        main  = "Superfície (3D)")
aspect3d(1, 1, 0.4)



		# -----------------------------------------------
		#		Marginais Projetadas na Conjunta
		# ------------------------------------------------

  		# ---- Parâmetros  ----

centroide  <- c(0, 0)
sigma1 <- 1
sigma2 <- 0.5
ro <- 0.7

desvios <- c(sigma1, sigma2)
Sigma <- diag(desvios)**2
Sigma[2,1] <- Sigma[1, 2] <- ro * prod(desvios)
Sigma
##      [,1] [,2]
## [1,] 1.00 0.35
## [2,] 0.35 0.25

  # Função de Densidade de Probabilidade Conjunta
densN2 <- function(a, b){
			mvtnorm::dmvnorm(cbind(a, b), 
						mean = centroide, 
						sigma = Sigma)
}

  # ---- Grade e densidade conjunta ----

lim <- c(-1, 1)*3
x <- seq(lim[1], lim[2], length.out = 200)
y <- seq(lim[1], lim[2], length.out = 200)

  # x varia mais rápido
grade <- expand.grid(x = x, y = y)     
z <- outer(x, y, densN2)

  # ALTERNATIVA
#z <- matrix(dmvnorm(as.matrix(grade), mean = centroide, sigma = Sigma),
#            nrow = length(x))

  # ---- Marginais (analíticas) ----

dx <- dnorm(x, centroide[1], sigma1)
dy <- dnorm(y, centroide[2], sigma2)

  # ---- Composição dos painéis ----
op <- par(no.readonly = TRUE)
layout(matrix(c(1, 0,
                2, 3), nrow = 2, byrow = TRUE),
       widths = c(3, 1), heights = c(1, 3))

    # --- Painel 1 (superior): marginal de X

par(mar = c(0, 4, 2, 0))
plot(x, dx, type = 'n', xlim = lim, ylim = c(0, max(dx) * 1.05),
     xaxs = 'i', yaxs = 'i', xaxt = 'n', ylab = 'f_X(x)', bty = 'n')
polygon(c(x, rev(x)), c(dx, rep(0, length(x))),
        col = adjustcolor('steelblue', alpha.f = 0.6), border = NA)
lines(x, dx, col = 'steelblue', lwd = 2)


	# ----------- Painel 2 (central): conjunta

par(mar = c(4, 4, 0, 0))
image(x, y, z, col = hcl.colors(10, 'viridis'),
      xlim = lim, ylim = lim, xaxs = 'i', yaxs = 'i',
      xlab = 'x', ylab = 'y')
contour(x, y, z, nlevels = 10, add = TRUE, drawlabels = FALSE,
        col = adjustcolor('white', alpha.f = 0.7))

	# ----------- Painel 3 (direito): marginal de Y, rotacionada

par(mar = c(4, 0, 0, 2))
plot(dy, y, type = 'n', xlim = c(0, max(dy) * 1.05), ylim = lim,
     xaxs = 'i', yaxs = 'i', yaxt = 'n', xlab = 'f_Y(y)', bty = 'n')
polygon(c(dy, rep(0, length(y))), c(y, rev(y)),
        col = adjustcolor('darkorange', alpha.f = 0.6), border = NA)
lines(dy, y, col = 'darkorange', lwd = 2)

  # restauração dos parâmetros gráficos
par(op)   

# MARGINAIS NÃO DEPENDEM DA CORRELAÇÃO

# Usando ggplot2 ---------------------------------------------------

library(ggplot2)
library(mvtnorm)
library(patchwork)   # para compor os painéis



lim <- c(-4, 4)
x <- seq(lim[1], lim[2], length.out = 200)
y <- seq(lim[1], lim[2], length.out = 200)
z <- outer(x, y, densN2)

df_conj   <- expand.grid(x = x, y = y)
df_conj$z <- densN2(df_conj$x, df_conj$y)

# df_conj <- expand.grid(x = x, y = y, z = as.vector(z))

  # Marginais (analíticas)
df_mx <- data.frame(x = x, d = dnorm(x, centroide[1], sigma1))
df_my <- data.frame(y = y, d = dnorm(y, centroide[2], sigma2))

# Painel central: conjunta
p_conj <- ggplot(df_conj, aes(x, y, z = z)) +
  geom_contour_filled(bins = 10, alpha = 0.9) +
  scale_x_continuous(limits = lim, expand = c(0, 0)) +
  scale_y_continuous(limits = lim, expand = c(0, 0)) +
  theme_minimal() +
  theme(legend.position = 'none') +
  labs(x = 'x', y = 'y', title = 'Conjunta + marginais')

  # Painel superior: marginal de X
p_mx <- ggplot(df_mx, aes(x, d)) +
  geom_area(fill = 'steelblue', alpha = 0.6) +
  geom_line(color = 'steelblue', linewidth = 1) +
  scale_x_continuous(limits = lim, expand = c(0, 0)) +
  theme_minimal() +
  labs(x = NULL, y = 'f_X(x)') +
  theme(axis.text.x = element_blank())

  # Painel direito: marginal de Y (rotacionada)
p_my <- ggplot(df_my, aes(d, y)) +
  geom_area(orientation = 'y', fill = 'darkorange', alpha = 0.6) +
  geom_path(color = 'darkorange', linewidth = 1) +
  scale_y_continuous(limits = lim, expand = c(0, 0)) +
  theme_minimal() +
  labs(x = 'f_Y(y)', y = NULL) +
  theme(axis.text.y = element_blank())

  # Composição: marginal X em cima, marginal Y à direita, conjunta no centro
((p_mx | patchwork::plot_spacer()) / (p_conj | p_my)) +
  patchwork::plot_layout(heights = c(1, 3), widths = c(3, 1))

# ----------------------------------------------------------------


		# ---------------------------------------------------
		#		Distribuições Condicionais: 
		#  Fatias da conjunta com média e variância variando
		# ---------------------------------------------------

# Usando R Base ------------------------------------------------------


library(mvtnorm)

 		# ---- Parâmetros  ----

centroide  <- c(0, 0)
sigma1 <- 1
sigma2 <- 0.5
ro <- 0.7

desvios <- c(sigma1, sigma2)
Sigma <- diag(desvios)**2
Sigma[2,1] <- Sigma[1, 2] <- ro * prod(desvios)
Sigma
##      [,1] [,2]
## [1,] 1.00 0.35
## [2,] 0.35 0.25

  # ---- Conjunta (grade só com x e y) ----

lim <- c(-1, 1)*3
x <- seq(lim[1], lim[2], length.out = 200)
y <- seq(lim[1], lim[2], length.out = 200)


df_conj   <- expand.grid(x = x, y = y)
df_conj$z <- mvtnorm::dmvnorm(as.matrix(df_conj), 
					mean = centroide, sigma = Sigma)

  # Matriz z[i, j] = f(x[i], y[j]); o expand.grid varia x mais rápido
z <- matrix(df_conj$z, nrow = length(x))
dim(z)
## [1] 200 200

  # Alternativa
zalt <- outer(x, y, function(a, b)mvtnorm::dmvnorm(cbind(a, b), 
					mean = centroide, sigma = Sigma))
dim(zalt)
## [1] 200 200
all.equal(z, zalt)
## [1] TRUE


		# ---- Condicionais Y | X = x0 (vetorizado) ----

xis0 <- c(-2, -1, 0, 1, 2)

  # Cores no estilo do ggplot (uma por x0)
n     <- length(xis0)
cores <- hcl(h = seq(15, 375, length.out = n + 1)[1:n], c = 100, l = 65)



  # inclinação da reta de regressão 
beta1    <- ro * sigma2/sigma1 #sY / sX 
beta1
## [1] 0.35

  # Desvio-padrão (constante em x0)
dp_cond <- sigma2 * sqrt(1 - ro^2)          
dp_cond
## [1] 0.3570714

mi_cond <- centroide[2] + beta1 * (xis0 - centroide[1])
medias <- data.frame(x0 = xis0, mi_cond = mi_cond)
medias
##   x0 mi_cond
## 1 -2   -0.70
## 2 -1   -0.35
## 3  0    0.00
## 4  1    0.35
## 5  2    0.70

op <- par(mar = c(4, 4, 4, 1))

  # Moldura: eixos fixos com proporção 1:1
plot(NA, xlim = lim, ylim = lim, asp = 1, xaxs = 'i', yaxs = 'i',
     xlab = 'x', ylab = 'y', bty = 'n')
grid(col = 'grey92', lty = 1)

  # Conjunta ao fundo
contour(x, y, z, nlevels = 10, drawlabels = FALSE,
        col = 'grey80', add = TRUE)

  # Retas verticais em x = x0
abline(v = xis0, lty = 2, col = "grey50")

  # Reta de regressão (média condicional)

mi_cond <- centroide[2] + beta1 * (xis0 - centroide[1])
abline(a = centroide[2] - beta1 * centroide[1], b = beta1,
       col = 'red', lwd = 2)

  # data frame - produto cartesiano
cond_df <- merge(medias, data.frame(y = y), by = NULL)
dim(cond_df)
## [1] 1000    3


cond_df$dens  <- dnorm(cond_df$y, cond_df$mi_cond, dp_cond)
head(cond_df)
##   x0 mi_cond         y         dens
## 1 -2   -0.70 -3.000000 1.093134e-09
## 2 -1   -0.35 -3.000000 1.224688e-12
## 3  0    0.00 -3.000000 5.249458e-16
## 4  1    0.35 -3.000000 8.608748e-20
## 5  2    0.70 -3.000000 5.401349e-24
## 6 -2   -0.70 -2.969849 1.876446e-09

names(cond_df)
## [1] "x0"      "mi_cond" "y"       "dens"

  # Escala
  # Pico de cada condicional ocupa 0.8 unidades em x
escala        <- 0.8 / dnorm(0, sd = dp_cond)
cond_df$xplot <- cond_df$x0 + cond_df$dens * escala


# Densidades condicionais (escalonadas)
for (i in seq_len(n)) {
  d <- cond_df[cond_df$x0 == xis0[i], ]
  lines(d$xplot, d$y, col = cores[i], lwd = 2)
}

  # Médias condicionais
points(medias$x0, medias$mi_cond, pch = 19, col = "red", cex = 1.5)

# Título e subtítulo
mtext("Condicionais Y | X = x0", side = 3, line = 2, font = 2, cex = 1.2)
mtext("Média desliza sobre a reta de regressão; largura constante",
      side = 3, line = 0.7, cex = 0.9)

par(op)


# Usando ggplot2 ----------------------------------------------------

library(ggplot2)
library(mvtnorm)

 		# ---- Parâmetros  ----

centroide  <- c(0, 0)
sigma1 <- 1
sigma2 <- 0.5
ro <- 0.7

desvios <- c(sigma1, sigma2)
Sigma <- diag(desvios)**2
Sigma[2,1] <- Sigma[1, 2] <- ro * prod(desvios)
Sigma
##      [,1] [,2]
## [1,] 1.00 0.35
## [2,] 0.35 0.25

  # ---- Conjunta (grade só com x e y) ----
lim <- c(-1, 1)*3
x <- seq(lim[1], lim[2], length.out = 200)
y <- seq(lim[1], lim[2], length.out = 200)

df_conj   <- expand.grid(x = x, y = y)
df_conj$z <- mvtnorm::dmvnorm(as.matrix(df_conj), 
					mean = centroide, sigma = Sigma)

  # ALTERNATIVA
# z <- outer(x, y, function(a, b) mvtnorm::dmvnorm(cbind(a, b), mean = mu, sigma = S))

		# ---- Condicionais Y | X = x0 (vetorizado) ----

xis0 <- c(-2, -1, 0, 1, 2)

  # inclinação da reta de regressão 
beta1    <- ro * sigma2/sigma1 #sY / sX 
beta1
## [1] 0.35

  # Desvio-padrão (constante em x0)
dp_cond <- sigma2 * sqrt(1 - ro^2)          
dp_cond
## [1] 0.3570714

mi_cond <- centroide[2] + beta1 * (xis0 - centroide[1])
medias <- data.frame(x0 = xis0, mi_cond = mi_cond)
medias
##   x0 mi_cond
## 1 -2   -0.70
## 2 -1   -0.35
## 3  0    0.00
## 4  1    0.35
## 5  2    0.70

  # data frame - produto cartesiano
cond_df <- merge(medias, data.frame(y = y), by = NULL)
dim(cond_df)
## [1] 1000    3

names(cond_df)

cond_df$dens  <- dnorm(cond_df$y, cond_df$mi_cond, dp_cond)
head(cond_df)
##   x0 mi_cond         y         dens
## 1 -2   -0.70 -3.000000 1.093134e-09
## 2 -1   -0.35 -3.000000 1.224688e-12
## 3  0    0.00 -3.000000 5.249458e-16
## 4  1    0.35 -3.000000 8.608748e-20
## 5  2    0.70 -3.000000 5.401349e-24
## 6 -2   -0.70 -2.969849 1.876446e-09

  # Escala
  # Pico de cada condicional ocupa 0.8 unidades em x
escala        <- 0.8 / dnorm(0, sd = dp_cond)
cond_df$xplot <- cond_df$x0 + cond_df$dens * escala


	# ---- Gráfico ----

ggplot() +
  geom_contour(data = df_joint, aes(x, y, z = z), color = 'grey80', bins = 10) +
  geom_vline(xintercept = xis0, linetype = 'dashed', color = 'grey50') +
  geom_abline(intercept = centroide[2] - beta1 * centroide[1], slope = beta1,
              color = 'red', linewidth = 1) +
  geom_path(data = cond_df, aes(xplot, y, group = x0, color = factor(x0)),
            linewidth = 1, show.legend = FALSE) +
  geom_point(data = medias, aes(x0, mi_cond), color = 'red', size = 3) +
  coord_fixed(xlim = lim, ylim = lim, expand = FALSE) +
  theme_minimal() +
  labs(title = 'Condicionais Y | X = x0',
       subtitle = 'Média desliza sobre a reta de regressão; largura constante',
       x = 'x', y = 'y')


## A fatia da conjunta é proporcional à condicional, pois f(x0, y) = f_X(x0)*
## f(y | x0), basta calcular dmvnorm(cbind(x0, y), centroide, Sigma) 
## para cada x0 e reescalar para o mesmo pico: as duas curvas coincidem.




		# ---------------------------------------------------
		#	Comparação: marginal vs. condicional (o efeito de ro)
		#
		# Ideia: sobrepor f_Y(y)0 (marginal) e f_Y|X=x0(y)(condicional) 
		#        para mostrar que a condicional é mais estreita.
		#
 		# ---------------------------------------------------

# Usando R Base ------------------------------------------------------

detach('package:ggplot2', unload = TRUE, character.only = TRUE)



 		# ---- Parâmetros  ----

centroide  <- c(0, 0)
sigma1 <- 1
sigma2 <- 0.5
ro <- 0.7

desvios <- c(sigma1, sigma2)
Sigma <- diag(desvios)**2
Sigma[2,1] <- Sigma[1, 2] <- ro * prod(desvios)
Sigma
##      [,1] [,2]
## [1,] 1.00 0.35
## [2,] 0.35 0.25

  # ---- Conjunta (grade só com x e y) ----

lim <- c(-1, 1)*3
#x <- seq(lim[1], lim[2], length.out = 200)
y <- seq(lim[1], lim[2], length.out = 300)

xis0 <- 1.5

  # inclinação da reta de regressão 
beta1    <- ro * sigma2/sigma1 #sY / sX 
beta1
## [1] 0.35

mi_cond <- centroide[2] + beta1 * (xis0 - centroide[1])
mi_cond
## [1] 0.525

  # Desvio-padrão (constante em x0)
dp_cond <- sigma2 * sqrt(1 - ro^2)
dp_cond
## [1] 0.3570714


# (usa os mesmos parâmetros e cálculos acima: y, mi_cond, dp_cond, sigma2, x0, ro)

dens_marg <- dnorm(y, centroide[2], sigma2)
dens_cond <- dnorm(y, mi_cond, dp_cond)

cor_marg <- 'steelblue'; cor_cond <- 'darkorange'

			# ------ Gráfico  ------

	# Parâmetros

  # cores
cor_marg <- 'steelblue'; cor_cond <- 'darkorange'

  # Título do gráfico
titulo <- bquote('Marginal de Y vs. condicional Y | X = ' * .(xis0))
titulo
## "Marginal de Y vs. Condicional Y | X = " * 1.5

  # Subtítulo do gráfico
subtit <- bquote(rho == .(ro) ~ '— condicional mais estreita:' ~
                 sigma[Y*"|"*X] == .(round(dp_cond, 2)) ~ 'vs.' ~
                 sigma[2] == .(sigma2))
subtit
## rho == 0.7 ~ "— condicional mais estreita:" ~ sigma[Y * "|" * 
    X] == 0.36 ~ "vs." ~ sigma[2] == 0.5


## Observações sobre bquote()
## list()	: o legend só interpreta cada elemento como expressão se legend for 
## 		  uma lista de expressões. Com c(), o bquote seria convertido em 
##		  texto e os símbolos não apareceriam.
## .()	: insere o valor atual da variável na expressão, então a legenda 
##		  acompanha qualquer mudança nos parâmetros.
## == 	: desenha o sinal de igual e ~ insere espaço; o texto entre aspas 
##		  é mantido como texto comum.
## * 		: concatena sem espaço (por exemplo, .(x0) * ":" cola os dois 
##		  pontos ao valor).
## Subscritos: mu[Y*"|"*X] produz μ com subscrito Y|X.

	# Construção do Gráfico

op <- par(mar = c(4, 4, 4, 1))

  # Controlar escala y para a legenda ainda tocar as curvas
fator <- fator <- 1.15

plot(NA, xlim = range(y), ylim = c(0, max(dens_marg, dens_cond) * fator),
     xaxs = 'i', yaxs = 'i', xlab = 'y', ylab = 'Densidade', bty = 'n')
## Argumentos que controlam a moldura do gráfico 
## (proporção, limites dos eixos e rótulos). 
## 
## asp = 1 (aspect ratio): Fixa a razão entre a escala do eixo y e a do eixo x.
##				   Com asp = 1, uma unidade em x ocupa exatamente o 
##				   mesmo comprimento físico na tela que uma unidade 
##				   em y. 
##		Isso importa quando os dois eixos estão na mesma unidade e a 
##		forma importa, como nas elipses de contorno da normal bivariada: 
##		sem asp = 1, um círculo apareceria como elipse achatada. 
##		É o equivalente do coord_fixed() do ggplot2. 
##		Quando asp é NA (padrão), o R estica o gráfico para preencher a 
##		janela.
##		Um efeito colateral: com asp = 1, o R pode deixar margens em branco 
##		nas laterais ou no topo, para respeitar a proporção.
##
## xaxs = "i" e yaxs = "i" (estilo dos eixos): Definem como o R calcula o 
##		intervalo do eixo a partir de xlim/ylim:
##
## 			"r" (padrão, regular): o R amplia o intervalo em 4% de cada 
##				lado. Se xlim = c(-3, 3), o eixo vai de cerca de 
##				-3,24 a 3,24.
##			"i" (internal): o eixo vai exatamente do limite inferior ao 
##				superior, sem folga.
##
## Por padrão, plot(NA, ...) colocaria "NA" ou "Index", então é preciso 
## defini-los. Aceitam também expressões, por exemplo xlab = expression(sigma[Y]) ou bquote(...), como fizemos no título.
##



grid(col = 'grey92', lty = 1)

 # Áreas sob fdp(polygon() fecha a região até a densidade 0)
polygon(c(y, rev(y)), c(dens_marg, rep(0, length(y))),
        col = adjustcolor(cor_marg, 0.4), border = NA)
polygon(c(y, rev(y)), c(dens_cond, rep(0, length(y))),
        col = adjustcolor(cor_cond, 0.4), border = NA)

 # Curvas das densidades
lines(y, dens_marg, col = cor_marg, lwd = 2)
lines(y, dens_cond, col = cor_cond, lwd = 2)

  # Médias das distribuições marginal e condicional
abline(v = centroide[2], lty = 2, col = cor_marg)
abline(v = mi_cond,      lty = 2, col = cor_cond)

  # Legenda com valores de variável
legend("topleft", bty = "n", lwd = 2, col = c(cor_marg, cor_cond), cex = 0.85,
       legend = list(bquote("Marginal de Y:" ~ mu[Y] == .(centroide[2]) ~ "," 
				~ sigma[2] == .(sigma2)), 
                     bquote("Condicional Y | X =" ~ .(xis0) * ":" ~ 
					mu[Y*"|"*X] == .(round(mi_cond, 3)) ~ "," 
				     ~ sigma[Y*"|"*X] == .(round(dp_cond, 2)))))

  # Título e Subtítulo
mtext(titulo, side = 3, line = 2,   font = 2, cex = 1.2)
mtext(subtit, side = 3, line = 0.7, cex = 0.9)

par(op)

## A condicional tem a mesma forma normal, mas está deslocada para 
## mi_cond = 0,525 (média de Y dado X = 1,5) e é mais estreita, 
## com dp = 0,36 contra 0,5 da marginal. 
## A redução da variância é o fator 1 - ro**2.

# ---------------------------------------------------------------------

# Usando ggplot2 ------------------------------------------------------

library(ggplot2)

 		# ---- Parâmetros  ----

centroide  <- c(0, 0)
sigma1 <- 1
sigma2 <- 0.5
ro <- 0.7

desvios <- c(sigma1, sigma2)
Sigma <- diag(desvios)**2
Sigma[2,1] <- Sigma[1, 2] <- ro * prod(desvios)
Sigma
##      [,1] [,2]
## [1,] 1.00 0.35
## [2,] 0.35 0.25

  # ---- Conjunta (grade só com x e y) ----

lim <- c(-1, 1)*3
#x <- seq(lim[1], lim[2], length.out = 200)
y <- seq(lim[1], lim[2], length.out = 300)

xis0 <- 1.5

  # inclinação da reta de regressão 
beta1    <- ro * sigma2/sigma1 #sY / sX 
beta1
## [1] 0.35

mi_cond <- centroide[2] + beta1 * (xis0 - centroide[1])
mi_cond
## [1] 0.525

  # Desvio-padrão (constante em x0)
dp_cond <- sigma2 * sqrt(1 - ro^2)
dp_cond
## [1] 0.3570714


rot <- c("Marginal de Y", paste0("Condicional Y | X = ", xis0))
 
  # data frame com valores densidade marginal e condicional
df <- data.frame(
  y    = rep(y, 2),
  dens = c(dnorm(y, centroide[2], sigma2), 	# marginal
           dnorm(y, mi_cond,      dp_cond)),	# condicional
  tipo = factor(rep(rot, each = length(y)), levels = rot)
)

  # data frame com as médias marginal e condicional
medias <- data.frame(m = c(centroide[2], mi_cond),
                     tipo = factor(rot, levels = rot))
medias
##       m                    tipo
## 1 0.000           Marginal de Y
## 2 0.525 Condicional Y | X = 1.5

  # Cores para marginal e condicional
  # setNames(): atribui nomes a um objeto e devolve o objeto já nomeado. 
cores <- setNames(c('steelblue', 'darkorange'), rot)
cores
##           Marginal de Y Condicional Y | X = 1.5 
##             "steelblue"            "darkorange"


			# -------- Gráfico --------

  # Título do gráfico
titulo <- bquote('Marginal de Y vs. condicional Y | X = ' * .(xis0))
titulo
## "Marginal de Y vs. condicional Y | X = " * 1.5

  # Subtítulo do gráfico
subtit <- bquote(rho == .(ro) ~ '— condicional mais estreita:' ~
                 sigma[Y*"|"*X] == .(round(dp_cond, 2)) ~ 'vs.' ~
                 sigma[2] == .(sigma2))
subtit
## rho == 0.7 ~ "— condicional mais estreita:" ~ sigma[Y * "|" * 
    X] == 0.36 ~ "vs." ~ sigma[2] == 0.5

  # Objeto gráfico
ggplot(df, aes(y, dens, color = tipo, fill = tipo)) +
  geom_area(alpha = 0.4, position = 'identity') +
  geom_line(linewidth = 1) +
  geom_vline(data = medias, aes(xintercept = m, color = tipo),
             linetype = 'dashed', show.legend = FALSE) +
  scale_color_manual(values = cores) +
  scale_fill_manual(values = cores) +
  theme_minimal() +
  theme(legend.position = 'top', legend.title = element_blank()) +
  labs(title = titulo, subtitle = subtit, x = 'y', y = 'Densidade')



		# ---------------------------------------------------
		#			Decomposição Espectral
		#
		# Ideia: sobrepor f_Y(y)0 (marginal) e f_Y|X=x0(y)(condicional) 
		#        para mostrar que a condicional é mais estreita.
		#
 		# ---------------------------------------------------

# Usando R Base ------------------------------------------------------

detach('package:ggplot2', unload = TRUE, character.only = TRUE)



 		# ---- Parâmetros  ----

centroide  <- c(0, 0)
sigma1 <- 1
sigma2 <- 0.5
ro <- 0.7

desvios <- c(sigma1, sigma2)
Sigma <- diag(desvios)**2
Sigma[2,1] <- Sigma[1, 2] <- ro * prod(desvios)
Sigma
##      [,1] [,2]
## [1,] 1.00 0.35
## [2,] 0.35 0.25

  # ---- Conjunta (grade só com x e y) ----

lim <- c(-1, 1)*3
x <- seq(lim[1], lim[2], length.out = 200)
y <- x

df_conj   <- expand.grid(x = x, y = y)
df_conj$z <- mvtnorm::dmvnorm(as.matrix(df_conj), mean = centroide, 
					sigma = Sigma)

  		# ---- Autovalores e autovetores ----

av    <- eigen(Sigma)
av
## $values
## [1] 1.1379571 0.1120429
## 
## $vectors
##            [,1]       [,2]
## [1,] -0.9303374  0.3667047
## [2,] -0.3667047 -0.9303374

## av$values	: autovalores (comprimentos dos eixos)
## av$vectors 	: autovetores (direções dos eixos)


  # comprimentos dos semi-eixos
raios <- sqrt(av$values) 
raios
## [1] 1.0667507 0.3347281

  # coluna j = semi-eixo j (direção * comprimento)      
A     <- av$vectors %*% diag(raios)
A    
##            [,1]       [,2]
## [1,] -0.9924381  0.1227464
## [2,] -0.3911825 -0.3114100

 		#---- Elipse de 1 desvio (distância de Mahalanobis = 1) ----

teta   <- seq(0, 2 * pi, length.out = 200)
pts    <- t(centroide + A %*% rbind(cos(teta), sin(teta)))
elipse <- data.frame(x = pts[, 1], y = pts[, 2])



		# ---- Eixos: um segmento por autovetor ----

eixos <- data.frame(x    = centroide[1] - A[1, ], y    = centroide[2] - A[2, ],
                    xfim = centroide[1] + A[1, ], yfim = centroide[2] + A[2, ])


		# ---- Subtítulo com símbolos gregos e valores ----

subtit <- bquote("Comprimentos:" ~ sqrt(lambda[1]) == .(round(raios[1], 2)) ~
                 "e" ~ sqrt(lambda[2]) == .(round(raios[2], 2)))


			# --------  Gráfico  -----

  # Matriz z[i, j] = f(x[i], y[j])
z <- matrix(df_conj$z, nrow = length(x))


op <- par(mar = c(4, 4, 4, 1))

  # Moldura 1:1
plot(NA, xlim = lim, ylim = lim, asp = 1, xaxs = 'i', yaxs = 'i',
     xlab = 'x', ylab = 'y', bty = 'n')
grid(col = 'grey92', lty = 1)

  # Conjunta ao fundo
contour(x, y, z, nlevels = 10, drawlabels = FALSE, col = 'grey70', add = TRUE)

  # Elipse de 1 desvio
lines(elipse$x, elipse$y, col = 'red', lwd = 2)

  # Eixos (setas nas duas pontas: code = 3)
arrows(x0 = eixos$x, y0 = eixos$y, x1 = eixos$xfim, y1 = eixos$yfim,
       length = 0.08, code = 3, col = 'blue', lwd = 2)

mtext('Eixos da elipse = autovetores de Sigma',
      side = 3, line = 2, font = 2, cex = 1.2)
mtext(subtit, side = 3, line = 0.7, cex = 0.9)

par(op)


## Sinal dos autovetores: o eigen pode devolver v ou -v. 
##		Como os eixos vão de mi - c*v até mi + c*v, o gráfico não depende 
##		do sinal.
##
## A elipse é um contorno da densidade. Ela corresponde ao nível 
##	   f_max * exp(-1/2), com f_max = dmvnorm(centroide, centroide, Sigma).
##
## Os semi-eixos são ortogonais (autovetores de matriz simétrica). 
##		Com asp = 1 e coord_fixed, isso aparece no gráfico como ângulo 
##		reto. Sem proporção fixa, a perpendicularidade seria distorcida.

# Usando ggplot2 ------------------------------------------------------

library(mvtnorm)
library(ggplot2)


 		# ---- Parâmetros  ----

centroide  <- c(0, 0)
sigma1 <- 1
sigma2 <- 0.5
ro <- 0.7

desvios <- c(sigma1, sigma2)
Sigma <- diag(desvios)**2
Sigma[2,1] <- Sigma[1, 2] <- ro * prod(desvios)
Sigma
##      [,1] [,2]
## [1,] 1.00 0.35
## [2,] 0.35 0.25

  # ---- Conjunta (grade só com x e y) ----

lim <- c(-1, 1)*3
x <- seq(lim[1], lim[2], length.out = 200)
y <- x

df_conj   <- expand.grid(x = x, y = y)
df_conj$z <- mvtnorm::dmvnorm(as.matrix(df_conj), mean = centroide, 
					sigma = Sigma)

  		# ---- Autovalores e autovetores ----

av    <- eigen(Sigma)
av
## $values
## [1] 1.1379571 0.1120429
## 
## $vectors
##            [,1]       [,2]
## [1,] -0.9303374  0.3667047
## [2,] -0.3667047 -0.9303374

## av$values		: autovalores (comprimentos dos eixos)
## av$vectors 	: autovetores (direções dos eixos)


  # comprimentos dos semi-eixos
raios <- sqrt(av$values) 
raios
## [1] 1.0667507 0.3347281

  # coluna j = semi-eixo j (direção * comprimento)      
A     <- av$vectors %*% diag(raios)
A    
##            [,1]       [,2]
## [1,] -0.9924381  0.1227464
## [2,] -0.3911825 -0.3114100

 		#---- Elipse de 1 desvio (distância de Mahalanobis = 1) ----

teta   <- seq(0, 2 * pi, length.out = 200)
pts    <- t(centroide + A %*% rbind(cos(teta), sin(teta)))
elipse <- data.frame(x = pts[, 1], y = pts[, 2])



		# ---- Eixos: um segmento por autovetor ----

eixos <- data.frame(x    = centroide[1] - A[1, ], y    = centroide[2] - A[2, ],
                    xfim = centroide[1] + A[1, ], yfim = centroide[2] + A[2, ])


		# ---- Subtítulo com símbolos gregos e valores ----

subtit <- bquote("Comprimentos:" ~ sqrt(lambda[1]) == .(round(raios[1], 2)) ~
                 "e" ~ sqrt(lambda[2]) == .(round(raios[2], 2)))


			# --------  Gráfico  -----


library(ggplot2)

ggplot() +
  geom_contour(data = df_conj, aes(x, y, z = z), color = 'grey70', bins = 10) +
  geom_path(data = elipse, aes(x, y), color = 'red', linewidth = 1) +
  geom_segment(data = eixos, aes(x = x, y = y, xend = xfim, yend = yfim),
               color = 'blue', linewidth = 0.8,
               arrow = arrow(length = unit(0.2, 'cm'), ends = 'both')) +
  coord_fixed(xlim = lim, ylim = lim, expand = FALSE) +
  theme_minimal() +
  labs(title = 'Eixos da elipse = autovetores de Sigma',
       subtitle = subtit, x = 'x', y = 'y')

# ------------------------------------------------------------------------



#  Montando --------------------------------------------------------------

  # Grade
x <- seq(-3, 3, length.out = 100)
y <- seq(-3, 3, length.out = 100)

  # Matriz de densidades (x = linhas, y = colunas)
z <- outer(x, y, dN2, medias = c(0, 0), dp = c(1, 0.7), ro = 0.7)

  # Superfície 3D interativa
rgl::persp3d(
  x, y, z,
  col      = "lightblue",
  alpha    = 0.9,
  front    = "lines",
  back     = "lines",
  lit      = TRUE,
  axes     = TRUE,
  xlab     = "x", ylab = "y", zlab = "densidade",
  main     = "Normal bivariada (ro = 0.7)"
)





# Em Andamento ---------------------------------------------------

  # Função vetorizada para funcionar no outer
  # Alternativa: Usar vectorize
densBiv <- function(x, y){
			mvtnorm::dmvnorm( cbind(x, y), mean = mi , sigma = Sigma)
		}

z <- outer(x.grid, y.grid , densBiv)

  contour(x.grid, y.grid, z, drawlabels=FALSE, 
#          main=substitute(paste(sigma[1], "=", sigma.x, ", ", sigma[2], "=", sigma.y,", ",rho,"=",rho.xy), 
#                          list(sigma.x = sigma_1[k], sigma.y = sigma_2[k], rho.xy = ro[k]))
          )


is.vector(x.grid)

mvtnorm::dmvnorm(c(0, 0), mean = mi , sigma = Sigma)

matriz <- matrix(3)
matriz

m <- matrix(NA, 4, 4)
m[lower.tri(m, diag = TRUE)] <- 1:10
m

  # construção de matriz simétrica
mat <- diag(1:3)
mat[lower.tri(mat, diag = FALSE)] <- 11:13
mat + t(mat)


		# --------------------------------------
		#		Pacote RGL
		# --------------------------------------

x <- seq(-5, 5, length.out = 200)
y <- seq(-5, 5, length.out = 200)

params <- expand.grid(
  sigma1 = c(0.5, 1, 2),
  sigma2 = c(0.5, 1, 2),
  rho    = c(-0.8, 0, 0.8)
)
params


