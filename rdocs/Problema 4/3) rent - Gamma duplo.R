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
# Dataset: rent99 | Resposta: rent | Família: Gama (GA)
#------------------------------------------------------------#

# --- Variáveis candidatas (escopo) ---
# Ajuste conforme o seu conjunto de dados
escopo <- ~ area + yearc + location + bath + kitchen + cheating

#------------------------------------------------------------#
# 1. MODELOS DE PARTIDA
#------------------------------------------------------------#

# 1a. Modelo completo (mu com todas, sigma constante)
fit_completo <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~ 1,
  family = GA(mu.link = "log", sigma.link = "log"),
  data = rent99
)

# 1b. Modelo nulo (apenas intercepto em mu e sigma) — para forward
fit_nulo <- gamlss(
  rent ~ 1,
  sigma.formula = ~ 1,
  family = GA(mu.link = "log", sigma.link = "log"),
  data = rent99
)

# 1c. Modelo de partida simples (para stepGAICAll.A e .B)
#     mu com uma variável, sigma constante
fit_partida <- gamlss(
  rent ~ area,
  sigma.formula = ~ 1,
  family = GA(mu.link = "log", sigma.link = "log"),
  data = rent99
)

#------------------------------------------------------------#
# 2. SELEÇÃO EM UM SUBMODELO POR VEZ (stepGAIC)
#------------------------------------------------------------#

# 2a. Submodelo de mu — backward (a partir do completo)
stepGAIC(fit_completo, what = "mu", direction = "backward")
# mu: rent ~ area + yearc + location + bath +  kitchen + cheating

# 2b. Submodelo de mu — forward (a partir do nulo)
stepGAIC(fit_nulo, what = "mu", direction = "forward", scope = escopo)
# mu: rent ~ area + yearc + cheating + location +  kitchen + bath 


# 2c. Submodelo de mu — both (a partir do completo)
stepGAIC(fit_completo, what = "mu", direction = "both", scope = escopo)
#mu: rent ~ area + yearc + location + bath +  kitchen + cheating

# 2d. Submodelo de sigma — backward (a partir do completo com sigma = ~ .)
#     Primeiro, ajustar um modelo com sigma contendo todas as candidatas
fit_sigma_completo <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~ area + yearc + location + bath + kitchen + cheating,
  family = GA(mu.link = "log", sigma.link = "log"),
  data = rent99
)

stepGAIC(fit_sigma_completo, what = "sigma", direction = "backward")
# Sigma:  ~ ~area + yearc +  location + cheating

# 2e. Submodelo de sigma — forward (a partir de sigma = ~1)
stepGAIC(fit_completo, what = "sigma", direction = "forward", scope = escopo)
# Sigma: ~yearc + cheating + location + area

# 2f. Submodelo de sigma — both
stepGAIC(fit_sigma_completo, what = "sigma", direction = "both", scope = escopo)
# Sigma:  ~area + yearc +  location + cheating


#------------------------------------------------------------#
# 3. SELEÇÃO EM TODOS OS SUBMODELOS
#------------------------------------------------------------#

# 3a. stepGAICAll.A
#     Forward em mu, depois sigma (respeitando a ordem mu, sigma)
#     Depois backward em sigma, depois mu
stepGAICAll.A(fit_partida, scope = escopo)
#mu: rent ~ area + cheating + yearc + location + kitchen + bath
#Sigma:rent ~ yearc + cheating +  location + area


# 3b. stepGAICAll.B
#     Testa entrada/saída de covariáveis de forma simultânea nos submodelos
stepGAICAll.B(fit_partida, scope = escopo, direction = "both")
#mu: rent ~ area + yearc + cheating + location + kitchen + bath
#Sigma: ~yearc + cheating + location + kitchen + bath



#------------------------------------------------------------------------------#---- 
#                            Modelos Gama - Identidade e log                   #
#------------------------------------------------------------------------------#----

fit1_GI <- gamlss(rent ~ area + yearc + cheating + location + kitchen + bath, 
                sigma.formula = rent ~area + yearc + location + cheating, 
                family = GA(mu.link = "identity", sigma.link = "log"));summary(fit1_GI)

wp(fit1_GI) 
plot(fit1_GI)


fit2_GI <- gamlss(rent ~ area + yearc + cheating + location + kitchen + bath, 
                sigma.formula = rent ~ yearc + cheating + location + kitchen + bath, 
                family = GA(mu.link = "identity", sigma.link = "log"));summary(fit2_GI)

wp(fit2_GI) 
plot(fit2_GI)

#------------------------------------------------------------------------------#---- 
#                            Modelos Gama - log e log                          #
#------------------------------------------------------------------------------#----

fit1_GL <- gamlss(rent ~ area + yearc + cheating + location + kitchen + bath, 
                  sigma.formula = rent ~area + yearc + location + cheating, 
                  family = GA(mu.link = "log", sigma.link = "log"));summary(fit1_GL)

wp(fit1_GL) 
plot(fit1_GL)


fit2_GL <- gamlss(rent ~ area + yearc + cheating + location + kitchen + bath, 
                  sigma.formula = rent ~ yearc + cheating + location + kitchen + bath, 
                  family = GA(mu.link = "log", sigma.link = "log"));summary(fit2_GL)

wp(fit2_GL) 
plot(fit2_GL)
