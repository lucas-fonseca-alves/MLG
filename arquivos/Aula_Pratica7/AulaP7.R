#******************* AJUSTES VIA GAMLSS *******************#

require(car)

#install.packages("gamlss")
require(gamlss)

#install.packages("gamlss.ggplots")
require(gamlss.ggplots) #pacote adicional para gerar graficos

#install.packages("ggplot2")
require(ggplot2)

#install.packages("qqboxplot")
require(qqboxplot)

# Antes de ajustar modelos usando a função gamlss, confira os drafs dos livros sob GAMLSS:

# 2015 - Flexible Regression and Smoothing: The GAMLSS packages in R

# 2017 - Distributions for Modelling Location, Scale and Shape: Using GAMLSS in R


#********************* APLICACAO 3 *********************#

# Um estudo com 654 jovens investigou as relações entre a capacidade pulmonar (medida pelo volume expiratório forçado,
# ou fev, em litros) e o status de tabagismo (Smoke), idade, altura e gênero

require(GLMsData)
data(lungcap); attach(lungcap)
#?lungcap
#head(lungcap)

Smoke <- as.factor(Smoke)

scatterplot(FEV~Age, regLine = T, smooth=F, boxplots=F, pch=16, xlab="idade",
 ylab="capacidade pulmonar",cex=1.2,cex.lab=1.5, cex.axis=1.5)

scatterplot(FEV~Ht, regLine = T, smooth=F, boxplots=F, pch=16, xlab="altura",
 ylab="capacidade pulmonar",cex=1.2,cex.lab=1.5, cex.axis=1.5)

plot(Smoke, FEV)
plot(Gender, FEV)


# Exercicio: Ajuste modelos de regressão normal para estes dados via gamlss


fitNO <- gamlss(FEV~Ht+Age+Smoke+Gender, sigma.formula = ~Ht+Age+Smoke+Gender, 
                family = NO2(mu.link = "identity", sigma.link = "log"))
summary(fitNO) 
wp(fitNO)
plot(fitNO)


# Ajuste marginal
f1 <- fitDist(FEV, type="realplus") 
f1$fits

fitGA <- gamlss(FEV~Ht+Age+Smoke+Gender, sigma.formula = ~Ht+Age+Smoke+Gender, 
                family = GA(mu.link = "identity", sigma.link = "log"))
summary(fitGA) 
wp(fitGA)
plot(fitGA)
#resid_wp(fitGA)
#resid_plots(fitGA) 


fitGIG <- gamlss(FEV~Ht+Age+Smoke+Gender, sigma.formula = ~Ht+Age+Smoke+Gender,
                 family = GIG(mu.link = "identity", sigma.link = "log" ))
summary(fitGIG) 
wp(fitGIG)
plot(fitGIG)
#resid_wp(fitGIG)
#resid_plots(fitGIG)

fitBCCG <- gamlss(FEV~Ht+Age+Smoke+Gender, sigma.formula = ~Ht+Age+Smoke+Gender,
                  nu.formula = ~1,  family =  BCCG(mu.link = "identity", sigma.link = "log" ))
summary(fitBCCG) 
wp(fitBCCG)
plot(fitBCCG)

fitBCPE <- gamlss(FEV~Ht+Age+Smoke+Gender, sigma.formula = ~Ht+Age+Smoke+Gender,
                  nu.formula = ~1,  family =  BCPE(mu.link = "identity", sigma.link = "log" ))
summary(fitBCPE) 
wp(fitBCPE)
plot(fitBCPE)
#resid_wp(fitBCPE)
#resid_plots(fitBCPE)


#Escolhendo a melhor distribuicao condicional

a <- chooseDist(fitNO, type="realAll")

getOrder(a) 



#Seleção automatica de covariáveis:

# Seleção automatizada - Seleção em apenas um submodelo:

# Selecionando apenas considerando o submodelo de mu usando - passo atrás:

stepGAIC(fitBCPE, what = "mu", direction = "backward")

# Selecionando apenas considerando o submodelo de sigma usando - passo atrás:

stepGAIC(fitBCPE, what = "sigma", direction = "backward")


# Selecionando apenas considerando o submodelo de mu usando - passo a frente:

# Modelo de partida
fitBCPE0 <- gamlss(FEV~Smoke, sigma.formula = ~Smoke+Gender,
                   nu.formula = ~1,  family =  BCPE(mu.link = "identity", sigma.link = "log" ))
summary(fitBCPE0)

# Selecionando apenas considerando o submodelo de mu usando - passo a frente:

stepGAIC(fitBCPE0, what = "mu", direction = "forward", scope=~Ht+Age+Smoke+Gender)

# Selecionando apenas considerando o submodelo de mu usando - passo a passo:

stepGAIC(fitBCPE0, what = "mu", direction = "both", scope=~Ht+Age+Smoke+Gender)


# Seleção automatizada - Em cada submodelo é aplicado o método forward, respeitando a ordem mu, sigma, nu, tau.
# Após é aplicado o método backward respeitando a ordem nu, sigma e mu: 


stepGAICAll.A(fitBCPE0, scope=~Ht+Age+Smoke+Gender)



fitBCPE0 <- gamlss(FEV~Ht+Age+Gender, sigma.formula = ~Smoke+Gender,
                   nu.formula = ~Gender, tau.formula=~Ht, 
                   family =  BCPE(mu.link = "identity", sigma.link = "log" ))
summary(fitBCPE0)
plot(fitBCPE0)
wp(fitBCPE0)

# Seleção automatizada - A entrada e/ou saída de covariáveis é testada de forma simultanea nos submodelos: 


stepGAICAll.B(fitBCPE)

# Modelo de partida
fitBCPE0 <- gamlss(FEV~Smoke, sigma.formula = ~1, nu.formula = ~1,
                   tau.formula = ~1,  family =  BCPE(mu.link = "identity", sigma.link = "log" ))
summary(fitBCPE0)


stepGAICAll.B(fitBCPE0, scope=~Ht+Age+Smoke+Gender, direction ="both")


fitBCPE0 <- gamlss(FEV~Ht+Gender+Age, sigma.formula = ~Ht+Gender+Age, nu.formula = ~Ht+Gender+Age,
                   tau.formula = ~Ht+Gender+Age,  family =  BCPE(mu.link = "identity", sigma.link = "log" ))
summary(fitBCPE0)



#********************* APLICACAO 4 *********************#

pulso <- scan("pulso.txt", list(pulsacao=0, habitof=0, peso=0))
attach(pulso)
pulsacao <- as.factor(pulsacao);
habitof <- as.factor(habitof)


fitBI <- gamlss(pulsacao~habitof+peso, 
                family =  BI(mu.link = "logit"))
summary(fitBI)
rqres.plot(fitBI)
resid_plots(fitBI)

fitBB <- gamlss(pulsacao~habitof+peso, sigma.formula=~1,  family =  BB(mu.link = "logit"))
summary(fitBB)
rqres.plot(fitBB)
resid_plots(fitBB)

# Exercício: Teste outras funções de ligação considerando ambas distribuições.


#********************* APLICACAO 5 *********************#

geriatra <- scan("geriatra.txt", list(quedas=0, intervencao=0, sexo=0, balanco=0, forca=0))
attach(geriatra)

# Informe previamente as variáveis que são fatores:
sexo <- as.factor(sexo); intervencao <- as.factor(intervencao)

fitPO <- gamlss(quedas ~intervencao+balanco+forca,  family =  PO(mu.link = "log"))
summary(fitPO)
rqres.plot(fitPO)
resid_plots(fitPO)

# Ajuste marginal
f1 <- fitDist(quedas, type="counts") 
f1$fits


a <-chooseDist(fitPO, type="counts")
getOrder(a)


fitDEL <- gamlss(quedas ~intervencao+balanco+forca, 
                 sigma.formula=~1, nu.formula=~intervencao+balanco+forca, method=RS(),
                 family =  DEL(mu.link = "log"))
summary(fitDEL)
rqres.plot(fitDEL)
resid_plots(fitDEL)

# Exercício: Ajuste outros modelos para dados de contagem a estes dados.


#********************* APLICACAO 6 *********************#


#Os dados polyps da biblioteca GLMsData contém informações de um estudo sobre o número
#de pólipos em pacientes com polipose adenomatosa familiar, após o tratamento com um
#novo medicamento (sulindac) ou com um placebo.  As seguintes variáveis foram observadas:
# Number: numero de polipos do individuo;
# Treatment: grupo de tratamento do individuo com níveis Drug e Placebo;
# Age: idade do indivíduo.

require(GLMsData)

data(polyps); attach(polyps)

fitPO <- gamlss(Number ~ Treatment+Age, family =  PO)
summary(fitPO)
rqres.plot(fitPO)
resid_plots(fitPO)


# Ajuste marginal
f1 <- fitDist(Number, type="counts") 
f1$fits

a <- chooseDist(fitPO, type="counts")
getOrder(a) 

fitNBI <- gamlss(Number ~ Treatment+Age, sigma.formula=~1, family =  NBI)
summary(fitNBI)
rqres.plot(fitNBI)
resid_plots(fitNBI)


fitNBI2 <- gamlss(Number ~ Treatment+Age, sigma.formula=~Treatment, family =  NBI)
summary(fitNBI2)
rqres.plot(fitNBI2)
resid_plots(fitNBI2)

fitDPO <- gamlss(Number ~ Treatment+Age, family =  DPO)
summary(fitDPO)
rqres.plot(fitDPO)
resid_plots(fitDPO)

# Observe que a estimativa de sigma é exp(2.2437)=9.428 >>1.

fitDPO2 <- gamlss(Number ~ Treatment+Age,~Treatment , family =  DPO)
summary(fitDPO2)
rqres.plot(fitDPO2)
resid_plots(fitDPO2)


fitGPO <- gamlss(Number ~ Treatment+Age,~Treatment, family =  GPO)
summary(fitGPO)
rqres.plot(fitGPO)
resid_plots(fitGPO)

fitPIG <- gamlss(Number ~ Treatment+Age,sigma.formula=~Treatment, family =  PIG)
summary(fitPIG)
rqres.plot(fitPIG)
resid_plots(fitPIG)

fitPIG2 <- gamlss(Number ~ Treatment+Age, ~ Treatment+Age, family =  PIG2)
summary(fitPIG2)
rqres.plot(fitPIG2)
resid_plots(fitPIG2)

fitDEL <- gamlss(Number ~ Treatment+Age, sigma.formula=~ Treatment+Age,
nu.formula=~1, family =  DEL)
summary(fitDEL)
rqres.plot(fitDEL)
resid_plots(fitDEL)



#********************* APLICACAO 7 *********************#


# Os dados são referentes a um estudo com 385 árvores de tília-de-folhas-pequenas cultivadas na
# Rússia. O objetivo é modelar a biomassa da folhagem, expressa em quilogramas, em função das
# seguintes covariáveis:
# DBH: diâmetro do tronco da árvore à altura do peito, medido em centímetros;
# Age: idade da árvore, expressa em anos;
# Origin: origem da árvore, categorizada em três níveis:  Coppice(rebrota de cepas),
# Natural (origem natural) e Planted (plantada). 

 require(GLMsData); data(lime); attach(lime)

# Foliage versus Age

dataF <- data.frame(Age, Foliage)
ggplot(dataF, aes(x=Age, y=Foliage)) +
  geom_point(size=2, shape=19)+
  xlab("Age")+ylab("Foliage")+
  theme_bw()+
  theme(
    axis.line = element_line(colour = "black"),
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16)
    )

# Foliage versus Origin

dataF <- data.frame(Origin, Foliage)
ggplot(dataF, aes(x=Origin, y=Foliage)) + 
    geom_boxplot(fill="slateblue", alpha=0.5) +
    xlab("Origin")+ylab("Foliage")+
  theme_bw()+
  theme( 
    axis.line = element_line(colour = "black"),
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    axis.title.x = element_text(
      size = 16,
      margin = margin(t = 20)  
    )
    )

# Histograma de Foliage

df <- data.frame(x=Foliage)
 ggplot(df,aes(x=x))+
    geom_histogram(aes(y = ..density..),colour='white',fill='#696969')+
    labs(x='Foliage',y='density')+
    scale_color_manual(values=colors)+
    theme_bw()+
    theme(axis.title.y=element_text(colour='black',size=16),
          axis.title.x=element_text(colour='black',size=16),
          axis.text=element_text(colour='black',size=14),
          panel.border=element_blank(),
          axis.line=element_line(colour='black'))


#---- Normal Fitted model ----#

# Covariates only in the mean

fit_NO1 <- gamlss(formula = Foliage~ Age+Origin, 
sigma.formula = ~1,
family = NO(mu.link = "log", sigma.link="log"), method = RS())
summary(fit_NO1)

#--- Diagnostics ---#

# Worm plot

resid_wp(fit_NO1, ylim=2) +
  labs(title = NULL)+
  theme_bw()+
  theme(
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    strip.text = element_text(size = 14),
    panel.background = element_rect(fill="white")
    )


# qqboxplot 

rq_NO1 <- resid(fit_NO1) #quantile residuals

dataR <-  data.frame(y = rq_NO1)
  ggplot(dataR, aes(y = rq_NO1)) +                       
  geom_qqboxplot(notch=TRUE, varwidth = TRUE, reference_dist="norm") +
  xlab("reference: normal distribution") +
  ylab("Residuals") +
  theme(
    panel.background = element_rect(fill = "white"),  
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 1),
    panel.grid = element_line(colour = "grey70"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.title.x = element_text(size = 16, margin = margin(t = 15)),
    axis.title.y = element_text(size = 16, margin = margin(r = 15)),
    axis.text = element_text(size = 14)
    )


# Bucket plot

bp(fit_NO1)



#---- Gamma Fitted model ----#

# Covariates only in the mean

fit_Ga1 <- gamlss(formula = Foliage~ Age+Origin, 
sigma.formula = ~1,
family = GA(mu.link = "log", sigma.link="log"), method = RS())
summary(fit_Ga1)

#--- Diagnostics ---#

# Worm plot

resid_wp(fit_Ga1, ylim=2) +
  labs(title = NULL)+
  theme_bw()+
  theme(
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    strip.text = element_text(size = 14),
    panel.background = element_rect(fill="white")
    )


# qqboxplot 

rq_Ga1 <- resid(fit_Ga1) #quantile residuals

dataR <-  data.frame(y = rq_Ga1)
  ggplot(dataR, aes(y = rq_Ga1)) +                       
  geom_qqboxplot(notch=TRUE, varwidth = TRUE, reference_dist="norm") +
  xlab("reference: normal distribution") +
  ylab("Residuals") +
  theme(
    panel.background = element_rect(fill = "white"),  
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 1),
    panel.grid = element_line(colour = "grey70"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.title.x = element_text(size = 16, margin = margin(t = 15)),
    axis.title.y = element_text(size = 16, margin = margin(r = 15)),
    axis.text = element_text(size = 14)
    )


# Bucket plot

bp(fit_Ga1)


#---- Inverse Gaussian Fitted model ----#

# Covariates only in the mean

fit_IG1 <- gamlss(formula = Foliage~ Age+Origin, sigma.formula = ~1,
family = IG(mu.link = "log", sigma.link="log"), method = RS())
summary(fit_IG1)

#--- Diagnostics ---#

# Worm plot

resid_wp(fit_IG1, ylim=2) +
  labs(title = NULL)+
  theme_bw()+
  theme(
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    strip.text = element_text(size = 14),
    panel.background = element_rect(fill="white")
    )


# qqboxplot 

rq_IG1 <- resid(fit_IG1) #quantile residuals

dataR <-  data.frame(y = rq_IG1)
  ggplot(dataR, aes(y = rq_IG1)) +                       
  geom_qqboxplot(notch=TRUE, varwidth = TRUE, reference_dist="norm") +
  xlab("reference: normal distribution") +
  ylab("Residuals") +
  theme(
    panel.background = element_rect(fill = "white"),  
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 1),
    panel.grid = element_line(colour = "grey70"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.title.x = element_text(size = 16, margin = margin(t = 15)),
    axis.title.y = element_text(size = 16, margin = margin(r = 15)),
    axis.text = element_text(size = 14)
    )


# Bucket plot

bp(fit_IG1)



# Ajuste marginal
f1 <- fitDist(Foliage, type="realplus") 
f1$fits

a <- chooseDist(fit_Ga1, type="realplus")
getOrder(a) 



#---- BCCG Fitted model ----#

# Covariates only in the mean

fit_BC1 <- gamlss(formula = Foliage~ Age+Origin, sigma.formula = ~1,
family = BCPE(mu.link = "log", sigma.link="log", nu.link="identity"), method = RS())
summary(fit_BC1)

#--- Diagnostics ---#

# Worm plot

resid_wp(fit_BC1, ylim=2) +
  labs(title = NULL)+
  theme_bw()+
  theme(
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    strip.text = element_text(size = 14),
    panel.background = element_rect(fill="white")
    )


# qqboxplot 

rq_BC1 <- resid(fit_BC1) #quantile residuals

dataR <-  data.frame(y = rq_BC1)
  ggplot(dataR, aes(y = rq_BC1)) +                       
  geom_qqboxplot(notch=TRUE, varwidth = TRUE, reference_dist="norm") +
  xlab("reference: normal distribution") +
  ylab("Residuals") +
  theme(
    panel.background = element_rect(fill = "white"),  
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 1),
    panel.grid = element_line(colour = "grey70"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.title.x = element_text(size = 16, margin = margin(t = 15)),
    axis.title.y = element_text(size = 16, margin = margin(r = 15)),
    axis.text = element_text(size = 14)
    )


# Bucket plot

bp(fit_BC1)


