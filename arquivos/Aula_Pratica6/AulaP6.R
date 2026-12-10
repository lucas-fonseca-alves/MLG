#******************* AJUSTES VIA GAMLSS *******************#

require(car)

#install.packages("gamlss")
require(gamlss)

#install.packages("gamlss.ggplots")
require(gamlss.ggplots) #pacote adicional para gerar graficos


# Antes de ajustar modelos usando a função gamlss, confira os drafs dos livros sob GAMLSS:

# 2015 - Flexible Regression and Smoothing: The GAMLSS packages in R

# 2017 - Distributions for Modelling Location, Scale and Shape: Using GAMLSS in R


#********************* APLICACAO 1 *********************#

# Para uma amostra de 64 ovelhas merino castradas (machos) em pastagem,
# os requisitos energéticos diários e o peso foram registrados.

require(GLMsData)
data(sheep); attach(sheep)

scatterplot(Energy~Weight, regLine = T, smooth=F, boxplots=F, pch=16, ylab="energia diária necessária",
 xlab="peso da ovelha",cex=1.2,cex.lab=1.5, cex.axis=1.5)
#identify(Weight, Energy) #ovelha 11


# ----->  O objetivo é explicar a energia diária necessária em função do peso

# Ajuste de um modelo de regressão normal homoscedástico

fitN1 <- gamlss(Energy ~ Weight, sigma.formula = ~ 1, 
                family = NO2(mu.link = "identity", sigma.link = "log"))
summary(fitN1) 

wp(fitN1) #wormplot baseado nos residuos quantilicos
plot(fitN1) #graficos de diagnostico baseado nos resíduos quantilicos

# Forma alternativa para gerar wormplot

resid_wp(fitN1)

# Forma alternativa para gerar os 4 gráficos de diagnóstico

resid_plots(fitN1) 


# Plotando separadamente os graficos obtidos via plot(fitN1):


# Residuos versus indices

rq <- fitN1$resid
a <- max(rq); b <- min(rq)
plot(rq, xlab="indice", ylab="resíduo quantílico", pch=16, ylim=c(b-1,a+1))
abline(2,0,lty=2)
abline(-2,0,lty=2)
identify(rq, n=3)

which(abs(resid(fitN1))>3) # Identificando quais pontos possuem resíduo maior do que 3

resid_index(fitN1) # forma alternativa já identificando os pontos

# Residuos versus valores ajustados

rq <- fitN1$resid
a <- max(rq); b <- min(rq)
plot(fitted(fitN1), rq, xlab="valores ajustados", ylab="resíduo quantílico", pch=16, ylim=c(b-1,a+1))
abline(2,0,lty=2)
abline(-2,0,lty=2)
identify(rq, n=3)

resid_mu(fitN1) #forma alternativa


#Forma da densidade empirica dos residuos quantilicos

plot(density(fitN1$resid), ylab="densidade", xlab="resíduos", main="")

# Ou ainda:

resid_density(fitN1)

# Gráfico quantil-quantil de probabilidades normais dos resíduos

resid_qqplot(fitN1)

# Ajuste de um modelo de regressão normal heteroscedástico

fitN2 <- gamlss(Energy ~ Weight, sigma.formula = ~ Weight, 
family = NO2(mu.link = "identity", sigma.link = "log"), method=RS())
summary(fitN2) 
wp(fitN2) 
plot(fitN2)


# Comparando os dois ajustes simultaneamente com relação a distribuição dos residuos

gg <- resid_qqplot(fitN1)
add_resid_qqplot(gg, fitN2)
model_qqplot(fitN1,fitN2)


#*********** Ajuste via MLG gama - Modelando apenas media *************#

fitG1 <- gamlss(Energy ~ Weight, sigma.formula =   ~ 1,
family = GA(mu.link = "identity", sigma.link = "log"))
summary(fitG1) 
wp(fitG1)
plot(fitG1)

#*********** Ajuste via MLG gama - Modelando media e variancia *************#

fitG2 <- gamlss(Energy ~ Weight, sigma.formula = ~Weight, family = GA(mu.link = "identity",sigma.link = "log"))
summary(fitG2) 
wp(fitG2)
plot(fitG2)


# A função fitDist indica a "melhor" distribuicao de probabilidades ajustada marginal
# o argumento type especifica o suporte das distribuições consideradas para o ajuste aos dados

?fitDist

# realAll:  Todas as distribuições continuas do gamlss com suporte (-infty, infty) e (0, infty)

# realline: Todas as distribuições continuas do gamlss com suporte (-infty, infty)

# realplus: Todas as distribuições continuas do gamlss com suporte (0, infty)

# real0to1: Todas as distribuições continuas do gamlss com suporte (0, 1), [0,1), (0,1] e [0,1]

# counts: Todas as distribuições do gamlss com suporte para dados de contagem 

# binom: Todas as distribuições do gamlss para dados do tipo binomial


f1 <- fitDist(Energy, type="realAll") 
f1$fits

#Distribuição marginal sugerida é a IGAMMA - gama inversa

fitIG <- gamlss(Energy ~ Weight, sigma.formula = ~Weight,
 family = IGAMMA(mu.link = "log", sigma.link = "log"))
summary(fitIG) 
wp(fitIG)
plot(fitIG)

fitSN2 <- gamlss(Energy ~ Weight, sigma.formula = ~Weight, nu.formula = ~Weight, 
family = SN2(mu.link = "identity", sigma.link = "log", nu.link = "log"), method=CG())
summary(fitSN2) 
wp(fitSN2)
plot(fitSN2)


fitRG <- gamlss(Energy ~ Weight, sigma.formula = ~1, 
family = RG(mu.link = "identity", sigma.link = "log"), method=RS())
summary(fitRG) 
wp(fitRG)
plot(fitRG)


fitBCCG <- gamlss(Energy ~ Weight, sigma.formula = ~1,nu.formula = ~1, 
family = BCCG(mu.link = "log",
sigma.link = "log"))
summary(fitBCCG) 
wp(fitBCCG)
plot(fitBCCG)

#********************* APLICACAO 2 *********************#

#Os dados do arquivo UN11 contêm diversas variáveis, incluindo
# ppgdp: o produto nacional bruto por pessoa em dólares americanos,
# fertility: o número de filhos por mulher;
# lifeExpF: Expectativa de vida para mulheres em anos

# Os dados são para 199 localidades, principalmente países membros da ONU,
#mas também outras áreas, como Hong Kong, que não são países independentes.
#Referência - WEISBERG, S.. Applied Linear Regression. John Wiley & Sons, Inc., 2014.


#install.packages("alr4"); 
#?UN11

require(alr4); data(UN11); attach(UN11)

scatterplot(fertility~log(ppgdp), regLine = T, smooth=F, boxplots=F, pch=16, xlab="produto nacional bruto por pessoa",
 ylab="taxa de fertilidade",cex=1.2,cex.lab=1.5, cex.axis=1.5)

scatterplot(fertility~lifeExpF, regLine = T, smooth=F, boxplots=F, pch=16, xlab="expectativa de vida feminina",
 ylab="Taxa de fertilidade",cex=1.2,cex.lab=1.5, cex.axis=1.5)


fitN1 <- gamlss(fertility~lifeExpF+log(ppgdp), sigma.formula = ~ lifeExpF+log(ppgdp), 
family = NO2(mu.link = "identity", sigma.link = "log"))
summary(fitN1) 
wp(fitN1) #Forma de U - indica necessidade de uma distribuicao com assimetria à direita
plot(fitN1)


f1 <- fitDist(fertility, type="realplus") 
f1$fits

#Distribuição marginal sugerida é a BCPE - Box-Cox power exponential distribution

fitBCPE <- gamlss(fertility~lifeExpF+log(ppgdp), sigma.formula = ~lifeExpF+log(ppgdp),
nu.formula = ~1, tau.formula = ~1, family = BCPE(mu.link = "log",
sigma.link = "log", nu.link="identity", tau.link ="log"))
summary(fitBCPE) 
wp(fitBCPE)
#resid_wp(fitBCPE)
plot(fitBCPE)
#resid_plots(fitBCPE) 


# Comparando os dois ajustes simultaneamente com relação a distribuição dos residuos

gg <- resid_qqplot(fitN1)
add_resid_qqplot(gg, fitBCPE)
model_qqplot(fitN1,fitBCPE)

