	# --------------------------------------------------------------- #
	#		Disciplina: EST065 - Estatística Computacional I	#
	#											#
	#	  			Gráficos em 3D					#
	# 											#
	# 		    Prof. Lupercio F. Bessegato - 2025-3			#
	# --------------------------------------------------------------- #


		# --------------------------------------
		#		Comando persp()
		# --------------------------------------

  # Exploring the Third Dimension with R: A Guide to the persp() Function
	https://www.r-bloggers.com/2023/09/exploring-the-third-dimension-with-r-a-guide-to-the-persp-function/

  		# -------- Gráfico de superfície simples 1 --------

  # função da superfície
func1 <- function(x, y) cos(sqrt(x**2 + y**2))

  # Dados
x <- seq(-5, 5, length.out = 50)
y <- seq(-5, 5, length.out = 50)
z <- outer(x, y, func1)

  # Perspectiva de superfície 3D
persp(x, y, z, 
	col = "lightblue", border = "black")  

  # Personalização da perspectiva:
  #	theta: rotação em torno de z (padrão: 0)
  #	phi: rotação em relação ao plano x-y (padrão: 15) 
persp(x, y, z, 
	col = "lightblue", border = "black", 
	theta = 60, phi = 20)

  # Dimensionando os eixoa
  #	scale = TRUE
persp(x, y, z, 
	col = "lightblue", border = "black", 
	scale = TRUE)


 		# -------- Gráfico de superfície simples 2 --------

  # função da superfície
func2 <- function(x, y) 2 * sin(sqrt(x**2 + y**2)) / sqrt(x**2 + y**2)

  # Dados
x <- seq(-10, 10, length.out = 100)
y <- seq(-10, 10, length.out = 100)
z <- outer(x, y, func2)

  # Perspectiva de superfície 3D
persp(x, y, z, 
	col = "lightblue", border = "black")  

  # Personalização da perspectiva:
  #	theta: rotação em torno de z (padrão: 0)
  #	phi: rotação em relação ao plano x-y (padrão: 15) 
persp(x, y, z, 
	col = "lightblue", border = "black", 
	theta = 60, phi = 20)

  # Dimensionando os eixoa
  #	scale = TRUE
persp(x, y, z, 
	col = "lightblue", border = "black", 
	scale = TRUE)



 		# -------- Gráfico de superfície simples 3 --------

  # função da superfície
func3 <- function(x, y) exp(-x**2 - y**2)

  # Dados
x <- seq(-2, 2, length.out = 50)
y <- seq(-2, 2, length.out = 50)
z <- outer(x, y, func3)

  # Perspectiva de superfície 3D
persp(x, y, z, 
	col = "lightblue", border = "black")  

  # Personalização da perspectiva:
  #	theta: rotação em torno de z (padrão: 0)
  #	phi: rotação em relação ao plano x-y (padrão: 15) 
persp(x, y, z, 
	col = "lightblue", border = "black", 
	theta = 60, phi = 20)

  # Dimensionando os eixoa
  #	scale = TRUE
persp(x, y, z, 
	col = "lightblue", border = "black", 
	scale = TRUE)



 		# -------- Gráfico de Distribuições Gaussianas --------

  # funções das superfícies gaussianas
gauss1 <- function(x, y) dnorm(sqrt(x^2 + y^2))
gauss2 <- function(x, y) dnorm(sqrt((x-2)^2 + (y-2)^2))
gauss3 <- function(x, y) dnorm(sqrt((x+2)^2 + (y+2)^2))


  # Dados
x <- seq(-10, 10, length.out = 50)
y <- seq(-10, 10, length.out = 50)
z1 <- outer(x, y, gauss1)
z2 <- outer(x, y, gauss2)
z3 <- outer(x, y, gauss3)

  # Gráficos múltiplos
par(mfrow = c(1, 3))

  # 1a. Superficie
persp(x, y, z1, xlab = "X", ylab = "Y", zlab = "Z1",
	col = "lightblue", border = NA, 
	theta = 30, phi = 30, 
	shade = 0.5, ticktype = "detailed", nticks = 5, 
	)

  # 2a. Superficie
persp(x, y, z2, , xlab = "X", ylab = "Y", zlab = "Z2",
	col = "lightblue", border = NA, 
	theta = 30, phi = 30, 
	shade = 0.5, ticktype = "detailed", nticks = 5)

  # 3a. Superficie
persp(x, y, z3, xlab = "X", ylab = "Y", zlab = "Z3", 
	 col = "lightblue", border = NA, 
	theta = 30, phi = 30,
	shade = 0.5, ticktype = "detailed", nticks = 5)


		# --------------------------------------
		#		Comando countour()
		# --------------------------------------

  # The contour function 
	https://r-charts.com/correlation/contour-plot/

  # Contour Plot in R
	https://www.geeksforgeeks.org/r-language/contour-plot-in-r/

  # Gráfico de superfície simples
x <- seq(-5, 5, length.out = 50)
y <- seq(-5, 5, length.out = 50)
func <- function(x, y) cos(sqrt(x**2 + y**2))
z <- outer(x, y, func)

  # Perspectiva de superfície 3D
persp(x, y, z, col = "lightblue", border = "black")  

  		# -------- Cone com vértice na origem --------

  # Dados 
x <- -10:10
y <- -10:10
z <- sqrt(outer(x ^ 2, y ^ 2, "+"))
rownames(z) <- x
colnames(z) <- y
z
  # Curvas de nível - Circunferências com centro na origem
contour(x = x, y = y, z = z,
        labcex = 1.2, labels = 1:10,
        lwd = 2, lty = 1) 
abline(h = c(-1, 1)*5, v = c(-1, 1)*5, lty = 2)

  # Circunferência com centro na origem
  #	Eixos entre 0 e 1
contour(z)

  # Circunferência com centro na origem
  #	Controle da qte de níveis (padrão: 10)
contour(x = x, y = y, z = z,
        nlevels = 20) 


  # Circunferência concêntricas (centro na origem)
  #	Controle gráfico das linhas de contorno
contour(x = x, y = y, z = z,
        labcex = 1.2, labels = 1:10,
        lwd = 2, lty = 1) 

 # Circunferência concêntricas (centro na origem)
  #	Controle das cores das linhas de contorno

  # única cor
contour(z,
        col = "gray")

  # paleta de cores
cores <- hcl.colors(10, "YlOrRd")
contour(z,
        col = cores)

  		# -------- Gráfico de superfície simples 1 --------

  # função da superfície
func <- function(x, y) cos(sqrt(x**2 + y**2))

  # Dados
x <- seq(-5, 5, length.out = 50)
y <- seq(-5, 5, length.out = 50)
z <- outer(x, y, func)

  # Gráfico de curvas de nível
contour(x, y, z)

 		# -------- Gráfico de superfície simples 2 --------

  # função da superfície
func2 <- function(x, y) 2 * sin(sqrt(x**2 + y**2)) / sqrt(x**2 + y**2)

  # Dados
x <- seq(-10, 10, length.out = 100)
y <- seq(-10, 10, length.out = 100)
z <- outer(x, y, func2)

  # Gráfico de curvas de nível
contour(x, y, z)


 		# -------- Gráfico de superfície simples 3 --------

  # função da superfície
func3 <- function(x, y) exp(-x**2 - y**2)

  # Dados
x <- seq(-2, 2, length.out = 50)
y <- seq(-2, 2, length.out = 50)
z <- outer(x, y, func3)

  # Gráfico de curvas de nível
contour(x, y, z)


		# -----------------------------------------------------
		#		Sobreposição de Curvas de Nível em Plot
		# -----------------------------------------------------



 
	# -----  Geração de Dados  ------

x <- rnorm(500)
y <- rnorm(500)
z <- MASS::kde2d(x, y, n = 50)

plot(x, y, pch = 19)
contour(z, lwd = 2, add = TRUE,
        col = hcl.colors(10, "Spectral"))

	# -----   Iris  -----

x <- iris$Petal.Length
y <- iris$Petal.Width
z <- MASS::kde2d(x, y, n = 50)


plot(x, y, pch = 19, 
	col = hcl.colors(3, "Dark 3")[as.numeric(iris$Species)])
contour(z, lwd = 2, 
	  col = "gray",
# col = hcl.colors(10, "Spectral"),
	  add = TRUE)


	# -----   Faithful  -----

x <- faithful$waiting
y <- faithful$eruption
z <- MASS::kde2d(x, y, n = 50)

plot(x, y, pch = 19)

contour(z, lwd = 2, 
	  col = "gray",
# col = hcl.colors(10, "Spectral"),
	  add = TRUE)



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


		# --------------------------------------
		#		Mapa de Calor (Heat Maps)
		# --------------------------------------

	# HCL-Based Color Palettes in grDevices, by Achim Zeileis, Paul Murrell
	  https://blog.r-project.org/2019/04/01/hcl-based-color-palettes-in-grdevices/

	# HCL-Based Color Palettes
	  https://colorspace.r-forge.r-project.org/articles/hcl_palettes.html




		# --------------------------------------
		#		Pacote rgl
		# --------------------------------------



  # A complete guide to 3D visualization device system in R - 
	R software and data visualization 
	https://www.sthda.com/english/wiki/a-complete-guide-to-3d-visualization-device-system-in-r-r-software-and-data-visualization


		# -------- Cone com vértice na origem --------

  # Dados 
x <- -10:10
y <- -10:10
z <- sqrt(outer(x ^ 2, y ^ 2, "+"))
rownames(z) <- x
colnames(z) <- y
cone.func <- function(x, y) sqrt(x**2 + y**2)
rgl::plot3d(cone.func, 
		xlim = c(-10, 10), 
		ylim = c(-10, 10), 
# col = viridis::viridis_pal(option="C")
)

  x = x,
  y = y,
  z = z,
#  type = "s"
)


 		# -------- Gráfico de superfície simples 1 --------

  # função da superfície
sup1.func <- function(x, y) cos(sqrt(x**2 + y**2))

  # Superfície 3D interativa
rgl::plot3d(sup1.func, 
		xlim = c(-5, 5), 
		ylim = c(-5, 5), 
# col = viridis::viridis_pal(option="C")
)
 


 		# -------- Gráfico de superfície simples 2 --------

  # função da superfície
sup2.func <- function(x, y) 2 * sin(sqrt(x^2 + y^2)) / sqrt(x^2 + y^2)


  # Superfície 3D interativa
rgl::plot3d(sup2.func, 
		xlim = c(-10, 10), 
		ylim = c(-10, 10), 
# col = viridis::viridis_pal(option="C")
)


 		# -------- Gráfico de superfície simples 3 --------

  # função da superfície
sup3.func <- function(x, y) exp(-x^2 - y^2)

 
  # Superfície 3D interativa
rgl::plot3d(sup3.func, 
		xlim = c(-2, 2), 
		ylim = c(-2, 2), 
# col = viridis::viridis_pal(option="C")
)


		# -------- Iris --------

rgl::plot3d(
  x = iris$Sepal.Length,
  y = iris$Sepal.Width,
  z = iris$Petal.Length,
  type = "s"
)


		# --------------------------------------
		#		Comando plotly
		# --------------------------------------



plotly::plot_ly(
  data = iris,
  x = ~Sepal.Length,
  y = ~Sepal.Width,
  z = ~Petal.Length,
  type = "scatter3d",
  mode = "markers",
  marker = list(size = 6)
)

		# ---------------------------------------------
		#	Exemplo 1 - Função de Duas variáveis
		# ---------------------------------------------

func <- function(x, y)   0.6*exp(-((x - 2)**2 + (y - 4)**2)/2) + 
				0.25*exp(-((x - 5)**2 + (y - 2)**2)/2) +
				0.15*exp(-((x - 3)**2 + (y - 6)**2)/2)

xis <- seq(0, 8, by = 0.1)
ipsilon <- seq(0, 8, by = 0.1)
ze <- outer(X = xis, Y = ipsilon, FUN = func)

			# ----- Perspectiva ------

persp(x = xis, y = ipsilon,z = ze, phi = 15, theta = 60, col = "orange", 
	shade = 0.00000001, ticktype = "detailed", lwd = 0.4)

			# ----- Contour Plot ------

  # Comando contour()
contour(x = xis, y = ipsilon, z = ze,col = "brown", lwd = 2, nlevels = 10)


			# ----- Perspectiva - Pacote rgl ------

  # Comando plot3d()
rgl::plot3d(func, xlim = c(0, 8), ylim = c(0, 8), 
	 col = viridis::viridis_pal(option="C"))


			# ----- Pacote plotly ------



		# --------------------------------------
		#	 Otimização - Função optim()
		# --------------------------------------


  # Função vetorizada para uso em optim
func2 <- function(xy){
  dif <- xy - c(2,4,5,2,3,6)
  return(-sum(c(0.6,0.25,0.15)*exp(-(dif[1:3*2]^2+dif[1:3*2-1]^2)/2)))
}#fim f "vetorizada"
#


maximo <-
optim(par = c(3, 3), fn = func2) # resulta num maximo global
optim(par = c(5, 4), fn = func2) # resulta num maximo local

#metodo SANN
estimativas<- -replicate(100,optim(par=c(6,4),fn=func2,method="SANN")$value)
hist(estimativas,col="orange",freq=F,breaks=25)
mean(estimativas<0.615 & estimativas > 0.605)
##
estimativas<- -replicate(100,optim(par=c(7,4),fn=func2,method="SANN")$value)
hist(estimativas,col="orange",freq=F,breaks=25)



		# -------------------------------------------------
		#	Exemplo 2 - Visualização de um Cone
		@			(Simple Right Circular Cone)
		# -------------------------------------------------




		# -------------------------------------------------
		#	Exemplo 3 - Visualização de um simples
		#			DEM (Digital Elevation Model)
		# -------------------------------------------------

  # Plotting a 3D surface plot with contour map overlay, using R
	https://stackoverflow.com/questions/1896419/plotting-a-3d-surface-plot-with-contour-map-overlay-using-r

  # rgl Overview, by Duncan Murdoch
https://cran.r-project.org/web/packages/rgl/vignettes/rgl.html

  # Plot 3D Topographic Map in R - R Bloggers
	https://www.r-bloggers.com/2014/02/plot-3d-topographic-map-in-r/

  # R na prática – Parte 31
	https://geokrigagem.com.br/r-na-pratica-parte-31-linguagem-r/

  # Surface plots
	https://dmurdoch.github.io/rgl/reference/persp3d.html


dim(volcano)
## [1] 87 61

head(volcano)

# Color palette
cores <- hcl.colors(10, "YlOrRd")



			# ----- Dados ------



   # Exagerando o relevo
z <- 2 * volcano

  # 10 m de espaçamento (S ao N)
x <- 10 * (1:nrow(z)) 

   # 10 m de espaçamento (E a W)
y <- 10 * (1:ncol(z))


			# ----- Perspectiva ------


op <- par()

par(bg = "gray")
  # border = NA - linhas de grade não são desenhadas
persp(x, y, z, theta = 135, phi = 30, 
      col = "brown", scale = FALSE,
    ltheta = -120, shade = 0.75, 
      border = NA, box = FALSE)
par(op)



			# ----- Contour Plot ------

contour(volcano,
        col = cores) 


			# ------ filled.contour() -----

filled.contour(volcano,
               color.palette = terrain.colors) 


  # adicionando eixos
filled.contour(volcano, plot.axes = {
  axis(1)
  axis(2)
  contour(volcano, add = TRUE, lwd = 2)
  }
)



==========================================================
			R-BLOGGERS
==========================================================
VERIFICAR FUNÇÃO SURFACE3D


library(rgl);
data(volcano);
z<-3*volcano;
x<-10*(1:nrow(z));
y<-10*(1:ncol(z));
zlim<-range(z);
zlen<-zlim[2]-zlim[1]+1;
colorlut<-terrain.colors(zlen,alpha=0);
col<-colorlut[z-zlim[1]+1];
rgl::open3d();
rgl::rgl.surface(x,y,z,color=col,alpha=1,back="lines");
#add the contour map in different color
colorlut <- heat.colors(zlen,alpha=1);
col<-colorlut[z-zlim[1]+1];
rgl::rgl.surface(x,y,matrix(1,nrow(z),ncol(z)),color=col,back="fill");


		# -------------------------------------------------
		#	Exemplo 7 - Distribuição Normal Bivariada
		# -------------------------------------------------

mi1 <- 0; mi2 <- 0
sigma1 <- 1; sigma2 <- 1
ro <- 0

cte <- 2*pi * sigma1 * sigma2 * sqrt( 1 - ro**2)

maximo <- 1/cte
maximo
## [1] 0.2228615

z_i <- function(x, mi, sigma) (x - mi)/sigma
z_2 <- function(x, mi2, sigma2) (x - mi2)/sigma2

ze <- function(x1, x2){
	z1 <- z_i(x1, mi1, sigma1)
	z2 <- z_i(x2, mi2, sigma2)
	return(z1**2 + z2**2 - 2*ro*z1*z2)
}

gauss.bi <- function(x1, x2) 1/cte * exp(-ze(x1, x2)/(2*(1 - ro**2)))	


   # superficie em 3D
rgl::plot3d(gauss.bi, xlim = c(-3, 3), ylim = c(-3, 3), 
#	 col = viridis::viridis_pal(option="C")
)


  # Contour plot da densidade
xis <- seq(-3, 3, by = 0.1)
ipsilon <- seq(-3, 3, by = 0.1)

ze <- outer(X = xis, Y = ipsilon, FUN = gauss.bi)

			# ----- Perspectiva ------

persp(x = xis, y = ipsilon,z = ze, phi = 15, theta = 60, col = "orange", 
	shade = 0.00000001, ticktype = "detailed", lwd = 0.4)

			# ----- Contour Plot ------

  # Comando contour()
contour(x = xis, y = ipsilon, z = ze, col = "brown", lwd = 2, nlevels = 5)

COMO TRAÇAR CURVA PARA DENSIDADE = 0????
			