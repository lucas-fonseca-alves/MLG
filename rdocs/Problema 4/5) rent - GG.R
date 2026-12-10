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
# Dataset: rent99 | Resposta: rent | Família: GG (Gama Generalizada)
# Modelando mu, sigma e nu (sem tau)
#------------------------------------------------------------#

library(gamlss)

# --- Variáveis candidatas (escopo) ---
escopo <- ~ area + yearc + location + bath + kitchen + cheating

#------------------------------------------------------------#
# 1. MODELOS DE PARTIDA
#------------------------------------------------------------#

# 1a. Modelo completo (mu, sigma e nu com todas as variáveis)
fit_completo <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~ area + yearc + location + bath + kitchen + cheating,
  nu.formula    = ~ area + yearc + location + bath + kitchen + cheating,
  family = GG,
  data = rent99
)

# 1b. Modelo nulo (apenas intercepto em todos os parâmetros)
fit_nulo <- gamlss(
  rent ~ 1,
  sigma.formula = ~ 1,
  nu.formula    = ~ 1,
  family = GG,
  data = rent99
)

# 1c. Modelo de partida simples (para stepGAICAll.A e .B)
fit_partida <- gamlss(
  rent ~ area,
  sigma.formula = ~ 1,
  nu.formula    = ~ 1,
  family = GG,
  data = rent99
)

#------------------------------------------------------------#
# 2. SELEÇÃO EM UM SUBMODELO POR VEZ (stepGAIC)
#------------------------------------------------------------#

# 2a. Submodelo de mu — backward
stepGAIC(fit_completo, what = "mu", direction = "backward")
#mu: rent ~ area + yearc + location + bath + kitchen + cheating

# 2b. Submodelo de mu — forward
stepGAIC(fit_nulo, what = "mu", direction = "forward", scope = escopo)
#mu: rent ~ area + yearc + cheating + location +  kitchen + bath

# 2c. Submodelo de mu — both
stepGAIC(fit_completo, what = "mu", direction = "both", scope = escopo)
#mu: rent ~ area + yearc + location + kitchen +  cheating

# 2d. Submodelo de sigma — backward
stepGAIC(fit_completo, what = "sigma", direction = "backward")
#Sigma:~area + yearc +  location + cheating

# 2e. Submodelo de sigma — forward
stepGAIC(fit_nulo, what = "sigma", direction = "forward", scope = escopo)
#Sigma: ~cheating + location + bath + yearc + kitchen + area

# 2f. Submodelo de sigma — both
stepGAIC(fit_completo, what = "sigma", direction = "both", scope = escopo)
#Sigma: ~area + yearc + location + cheating

# 2g. Submodelo de nu (assimetria) — backward
stepGAIC(fit_completo, what = "nu", direction = "backward")
#nu: ~year

# 2h. Submodelo de nu (assimetria) — forward
stepGAIC(fit_nulo, what = "nu", direction = "forward", scope = escopo)
#nu:  ~cheating +  area + yearc + location + bath + kitchen

# 2i. Submodelo de nu (assimetria) — both
stepGAIC(fit_completo, what = "nu", direction = "both", scope = escopo)
#nu: ~yearc

#------------------------------------------------------------#
# 3. SELEÇÃO EM TODOS OS SUBMODELOS
#------------------------------------------------------------#

# 3a. stepGAICAll.A (forward em mu, sigma, nu; backward em nu, sigma, mu)
stepGAICAll.A(fit_partida, scope = escopo)
# mu: rent ~ area + yearc + cheating + location + kitchen + bath, 
# sigma: ~yearc + cheating + location + area, 
# nu: ~yearc,


# 3b. stepGAICAll.B (entrada/saída simultânea nos submodelos)
stepGAICAll.B(fit_partida, scope = escopo, direction = "both")

# mu: rent ~ area + yearc + location + cheating + kitchen + bath 
# sigma: ~yearc + location + cheating + kitchen + bath 
# nu: ~yearc + location + cheating + kitchen + bath


#------------------------------------------------------------------------------#---- 
# Modelo Gama Generalizada - log,log,identidade (melhor, menos sensível a retirada de pontos)#
#------------------------------------------------------------------------------#----

fit1_GG <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~ area + yearc +  location + cheating,
  nu.formula    = ~yearc,
  family = GG,
  data = rent99
);summary(fit1_GG)

wp(fit1_GG)
plot(fit1_GG)


fit2_GG <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~yearc + location + cheating + kitchen + bath,
  nu.formula    = ~yearc,
  family = GG,
  data = rent99
);summary(fit2_GG)

wp(fit2_GG)
plot(fit2_GG)

fit3_GG <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~cheating + location + bath + yearc + kitchen + area,
  nu.formula    = ~yearc,
  family = GG,
  data = rent99
);summary(fit3_GG)

wp(fit3_GG)
plot(fit3_GG)


fit4_GG <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~area + yearc +  location + cheating,
  nu.formula    =~cheating +  area + yearc + location + bath + kitchen,
  family = GG,
  data = rent99
);summary(fit4_GG)

wp(fit4_GG)
plot(fit4_GG)


fit5_GG <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~area + yearc +  location + cheating,
  nu.formula    = ~yearc + location + cheating + kitchen + bath,
  family = GG,
  data = rent99
);summary(fit5_GG)

wp(fit5_GG)
plot(fit5_GG)


fit6_GG <- gamlss(
  rent ~ area + yearc + location + kitchen +  cheating,
  sigma.formula = ~area + yearc +  location + cheating,
  nu.formula    = ~yearc,
  family = GG,
  data = rent99
);summary(fit6_GG)

wp(fit6_GG)
plot(fit6_GG)

fit7_GG <- gamlss(
  rent ~ area + yearc + location + kitchen +  cheating,
  sigma.formula = ~area + yearc +  location + cheating,
  nu.formula    = ~cheating +  area + yearc + location + bath + kitchen,
  family = GG,
  data = rent99
);summary(fit7_GG)

wp(fit7_GG)
plot(fit7_GG)


fit8_GG <- gamlss(
  rent ~ area + yearc + location + kitchen +  cheating,
  sigma.formula = ~area + yearc +  location + cheating,
  nu.formula    = ~yearc + location + cheating + kitchen + bath,
  family = GG,
  data = rent99
);summary(fit8_GG)

wp(fit8_GG)
plot(fit8_GG)


fit9_GG <- gamlss(
  rent ~ area + yearc + location + kitchen +  cheating,
  sigma.formula = ~yearc + location + cheating + kitchen + bath,
  nu.formula    = ~yearc,
  family = GG,
  data = rent99
);summary(fit9_GG)

wp(fit9_GG)
plot(fit9_GG)


fit10_GG <- gamlss(
  rent ~ area + yearc + location + kitchen +  cheating,
  sigma.formula = ~yearc + location + cheating + kitchen + bath,
  nu.formula    = ~cheating +  area + yearc + location + bath + kitchen,
  family = GG,
  data = rent99
);summary(fit10_GG)

wp(fit10_GG)
plot(fit10_GG)


fit10_GG <- gamlss(
  rent ~ area + yearc + location + kitchen +  cheating,
  sigma.formula = ~yearc + location + cheating + kitchen + bath,
  nu.formula    = ~yearc + location + cheating + kitchen + bath,
  family = GG,
  data = rent99
);summary(fit10_GG)

wp(fit10_GG)
plot(fit10_GG)

fit11_GG <- gamlss(
  rent ~ area + yearc + location + kitchen +  cheating,
  sigma.formula = ~cheating + location + bath + yearc + kitchen + area,
  nu.formula    = ~yearc,
  family = GG,
  data = rent99
);summary(fit11_GG)

wp(fit11_GG)
plot(fit11_GG)

fit12_GG <- gamlss(
  rent ~ area + yearc + location + kitchen +  cheating,
  sigma.formula = ~cheating + location + bath + yearc + kitchen + area,
  nu.formula    = ~cheating +  area + yearc + location + bath + kitchen,
  family = GG,
  data = rent99
);summary(fit12_GG)

wp(fit12_GG)
plot(fit12_GG)


fit13_GG <- gamlss(
  rent ~ area + yearc + location + kitchen +  cheating,
  sigma.formula = ~cheating + location + bath + yearc + kitchen + area,
  nu.formula    = ~yearc + location + cheating + kitchen + bath,
  family = GG,
  data = rent99
);summary(fit13_GG)

wp(fit13_GG)
plot(fit13_GG)