#LEIA O README

#Pacote necessário para rodar o source
library(here)

#Pacote onde os dados estão
library(GLMsData)

#Pacotes necessários para as análises
library(tidyverse)
library(psych)
library(ggcorrplot)
library(patchwork) #Usado para colocar os gráficos em grid
library(rstatix)


#Para os modelos de MLG
library(MASS)
library(glmtoolbox)#envelopes
library(alr4)
library(statmod)
library(gamlss)
library(gnm)

#Função de mudança relativa:
# Calculo da mudança relativa
MR <- function(a,b) cat("Mudança relativa = ", round(as.numeric((b/a-1)*100),2), "%","\n")
