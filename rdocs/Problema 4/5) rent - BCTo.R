source(here::here("rdocs/Pacotes", "Pacotes.R"))

#Dados
data(rent99)

rent99 <- rent99 %>% 
  dplyr::select(rent, 
                area,
                yearc,
                location,
                bath,
                kitchen,
                cheating) %>% 
  dplyr::mutate(yearc = trunc(yearc))

attach(rent99)



#------------------------------------------------------------------------------#---- 
#                            Métodos automatizados                             #
#------------------------------------------------------------------------------#----

#------------------------------------------------------------#
# Seleção automática de covariáveis com gamlss
# Dataset: rent99 | Resposta: rent | Família: BCTo
# Modelando mu, sigma e nu (tau constante)
#------------------------------------------------------------#

# --- Variáveis candidatas (escopo) ---
# O escopo agora será aplicado aos submodelos de mu, sigma e nu
escopo <- ~ area + yearc + location + bath + kitchen + cheating

#------------------------------------------------------------#
# 1. MODELOS DE PARTIDA
#------------------------------------------------------------#

# 1a. Modelo completo (mu, sigma e nu com todas as variáveis; tau constante)
fit_completo <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~ area + yearc + location + bath + kitchen + cheating,
  nu.formula = ~ area + yearc + location + bath + kitchen + cheating,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
)

# 1b. Modelo nulo (apenas intercepto em todos os parâmetros)
fit_nulo <- gamlss(
  rent ~ 1,
  sigma.formula = ~ 1,
  nu.formula = ~ 1,
  tau.formula = ~ 1,
  family = BCTo,
  data = rent99
)

# 1c. Modelo de partida simples (para stepGAICAll.A e .B)
#     Apenas mu com uma variável, sigma e nu constantes
fit_partida <- gamlss(
  rent ~ area,
  sigma.formula = ~ 1,
  nu.formula = ~ 1,
  tau.formula = ~ 1,
  family = BCTo,
  data = rent99
)

#------------------------------------------------------------#
# 2. SELEÇÃO EM UM SUBMODELO POR VEZ (stepGAIC)
#------------------------------------------------------------#

# 2a. Submodelo de mu — backward
stepGAIC(fit_completo, what = "mu", direction = "backward")
#mu: rent ~ area + yearc + location + bath +  cheating


# 2b. Submodelo de mu — forward
stepGAIC(fit_nulo, what = "mu", direction = "forward", scope = escopo)
#mu: rent ~ area + yearc + cheating + location +  kitchen + bath

# 2c. Submodelo de mu — both
stepGAIC(fit_completo, what = "mu", direction = "both", scope = escopo)
#mu: rent ~ area + yearc + location + bath +  cheating

# 2d. Submodelo de sigma — backward
stepGAIC(fit_completo, what = "sigma", direction = "backward")
#Sigma: area + yearc + location + cheating

# 2e. Submodelo de sigma — forward
stepGAIC(fit_nulo, what = "sigma", direction = "forward", scope = escopo)
#Sigma: ~area + yearc + location + kitchen + cheating + bath


# 2f. Submodelo de sigma — both
stepGAIC(fit_completo, what = "sigma", direction = "both", scope = escopo)
#Sigma: ~area + yearc + location + cheating


# 2g. Submodelo de nu (assimetria) — backward
stepGAIC(fit_completo, what = "nu", direction = "backward")
#nu:~yearc +  kitchen

# 2h. Submodelo de nu (assimetria) — forward
stepGAIC(fit_nulo, what = "nu", direction = "forward", scope = escopo)
#nu:~area +  cheating + bath + yearc + location,

# 2i. Submodelo de nu (assimetria) — both
stepGAIC(fit_completo, what = "nu", direction = "both", scope = escopo)
#nu:~yearc +  kitchen
#------------------------------------------------------------#
# 3. SELEÇÃO EM TODOS OS SUBMODELOS
#------------------------------------------------------------#

# 3a. stepGAICAll.A (forward em mu, sigma, nu; backward em nu, sigma, mu)
stepGAICAll.A(fit_partida, scope = escopo)
# mu: rent ~ area + yearc + cheating + location + kitchen + bath
# Sigma: ~yearc + cheating + location + area
# nu: ~yearc + kitchen,


# 3b. stepGAICAll.B (entrada/saída simultânea nos submodelos)
stepGAICAll.B(fit_partida, scope = escopo, direction = "both")
# mu: rent ~ area + yearc + cheating + location + kitchen + bath
# Sigma:~yearc + cheating + location + kitchen + bath
# nu: ~yearc + cheating + location + kitchen + bath


#------------------------------------------------------------------------------#---- 
#                           BCTo ligações default                             #
#------------------------------------------------------------------------------#----

#ÓTIMOS
fit1_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula = ~ area + yearc + location + cheating,
  nu.formula = ~ yearc +  kitchen,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit1_BCTo)

wp(fit1_BCTo)
plot(fit1_BCTo)




#ÓTIMO
fit2_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula = ~ area + yearc + location + cheating,
  nu.formula = ~ area +  cheating + bath + yearc + location,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit2_BCTo)

wp(fit2_BCTo)
plot(fit2_BCTo)


fit3_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula = ~yearc + cheating + location + kitchen + bath,
  nu.formula = ~yearc +  kitchen,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit3_BCTo)

wp(fit3_BCTo)
plot(fit3_BCTo)

fit4_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula = ~yearc + cheating + location + kitchen + bath,
  nu.formula = ~area +  cheating + bath + yearc + location,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit4_BCTo)

wp(fit4_BCTo)
plot(fit4_BCTo)


fit5_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula =  ~area + yearc + location + kitchen + cheating + bath,
  nu.formula = ~yearc +  kitchen,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit5_BCTo)

wp(fit5_BCTo)
plot(fit5_BCTo)

fit6_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula =  ~area + yearc + location + kitchen + cheating + bath,
  nu.formula = ~area +  cheating + bath + yearc + location,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit6_BCTo)

wp(fit6_BCTo)
plot(fit6_BCTo)


fit7_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula = ~ area + yearc + location + cheating,
  nu.formula = ~ yearc +  kitchen,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit7_BCTo)

wp(fit7_BCTo)
plot(fit7_BCTo)


fit8_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula = ~ area + yearc + location + cheating,
  nu.formula = ~ area +  cheating + bath + yearc + location,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit8_BCTo)

wp(fit8_BCTo)
plot(fit8_BCTo)


fit9_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula = ~yearc + cheating + location + kitchen + bath,
  nu.formula = ~yearc +  kitchen,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit9_BCTo)

wp(fit9_BCTo)
plot(fit9_BCTo)

fit10_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula = ~yearc + cheating + location + kitchen + bath,
  nu.formula = ~area +  cheating + bath + yearc + location,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit10_BCTo)

wp(fit10_BCTo)
plot(fit10_BCTo)

#Não convergiu com 20 tentativas
fit11_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula =  ~area + yearc + location + kitchen + cheating + bath,
  nu.formula = ~yearc +  kitchen,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit11_BCTo)

wp(fit11_BCTo)
plot(fit11_BCTo)

fit12_BCTo <- gamlss(
  rent ~ area + yearc + cheating + location +  kitchen + bath,
  sigma.formula =  ~area + yearc + location + kitchen + cheating + bath,
  nu.formula = ~area +  cheating + bath + yearc + location,
  tau.formula = ~ 1, # Mantendo tau constante
  family = BCTo,
  data = rent99
);summary(fit12_BCTo)

wp(fit12_BCTo)
plot(fit12_BCTo)



library(gamlss)
library(dplyr) # Para manipulação da tabela

# 1. Coloque os modelos em uma lista (excluí o fit11 que não convergiu)
lista_modelos <- list(
  "fit1"  = fit1_BCTo,
  "fit2"  = fit2_BCTo,
  "fit3"  = fit3_BCTo,
  "fit4"  = fit4_BCTo,
  "fit5"  = fit5_BCTo,
  "fit6"  = fit6_BCTo,
  "fit7"  = fit7_BCTo,
  "fit8"  = fit8_BCTo,
  "fit9"  = fit9_BCTo,
  "fit10" = fit10_BCTo,
  # "fit11" = fit11_BCTo, # Não convergiu, então não é confiável para comparar
  "fit12" = fit12_BCTo
)

# 2. Extrair AIC, BIC e Graus de Liberdade (df)
resultados <- data.frame(
  Modelo = names(lista_modelos),
  AIC = sapply(lista_modelos, AIC),
  BIC = sapply(lista_modelos, BIC),
  df = sapply(lista_modelos, function(m) m$df.fit)
)

# 3. Calcular a diferença de AIC em relação ao melhor modelo (Delta AIC)
resultados <- resultados %>%
  mutate(
    Delta_AIC = round(AIC - min(AIC, na.rm = TRUE), 2),
    AIC = round(AIC, 2),
    BIC = round(BIC, 2)
  ) %>%
  arrange(AIC) # Ordenar do menor AIC para o maior

# 4. Visualizar a tabela rankeada
print(resultados)
