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

str(rent99)

caminho_Problema4 <- "resultados/Problema 4/rent - Exploratória"

#------------------------------------------------------------------------------#---- 
#               Correlação e medidas resumo gerais                             #
#------------------------------------------------------------------------------#----

mat_cor <- cor(rent99[, 1:3])

ggcorrplot(mat_cor,
           method = "square",       # ou "circle"
           #type   = "upper",        # mostra só o triângulo inferior
           lab    = TRUE,           # mostra os valores
           lab_size = 3,
           colors = c("firebrick", "white", "steelblue"),
           title = "Matriz de correlação",
           ggtheme = theme_minimal())
ggsave("Correlacao_rent.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


# Selecionar as variáveis (rent + preditoras)
vars <- rent99 %>% dplyr::select(rent, location, bath, kitchen, cheating)

vars_num <- vars %>%
  mutate(
    location = as.numeric(as.character(location)),
    bath     = as.numeric(as.character(bath)),
    kitchen  = as.numeric(as.character(kitchen)),
    cheating = as.numeric(as.character(cheating))
  )

# Matriz mista
mat <- psych::mixedCor(vars_num)
mat$rho   # a matriz de correlações



library(polycor)

mat_het <- hetcor(vars)   # 'vars' pode conter os fatores originais
mat_het$correlations 


# Visualizar
ggcorrplot::ggcorrplot(mat_het$correlations,
                       type = "lower", lab = TRUE,
                       colors = c("firebrick", "white", "steelblue"),
                       title = "Correlações mistas")


# Para location (3 níveis) × bath (2 níveis): simulação de Monte Carlo
chisq.test(table(location, bath), simulate.p.value = TRUE, B = 10000)

chisq.test(table(location,kitchen), simulate.p.value = TRUE, B = 10000)

chisq.test(table(location,cheating))

# Para tabelas 2×2 (bath × kitchen, etc.): Fisher
fisher.test(table(bath, kitchen))

chisq.test(table(bath,cheating))
chisq.test(table(kitchen,cheating))




cramer_v(table(location, cheating))   # provavelmente o maior
cramer_v(table(bath,     kitchen))
cramer_v(table(bath,     cheating))
cramer_v(table(kitchen,  cheating))
cramer_v(table(location, bath))       # mesmo não-significante
cramer_v(table(location, kitchen))

#Em teoria, dá pra usar todas pq a força das correlações é fraca.

#------------------------------------------------------------------------------#---- 
#                         Variáveis individuais                                #
#------------------------------------------------------------------------------#----

#*** rent (Resposta)***#
psych::describe(rent)

summary(rent)

ggplot(rent99 ,aes(x = rent)) +
  geom_histogram(bins = 15, fill = "steelblue", color = "white") +
  labs(x = 'Valor do aluguel líquido mensal (rent)', y = "Frequência") +
  theme_minimal()
ggsave("Histograma_rent.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


ggplot(rent99, aes(x = "", y = rent)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  stat_summary(fun = mean, geom = "point",
               shape = 18, size = 4, color = "white") +
  labs(x = NULL, y = 'Valor do aluguel líquido mensal (rent)') +
  theme_minimal()
ggsave("Boxplot_rent.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


#*** Area***#
psych::describe(area)

summary(area)

ggplot(rent99 ,aes(x = area)) +
  geom_histogram(bins = 15, fill = "steelblue", color = "white") +
  labs(x = 'Área útil em metros quadrados (area)', y = "Frequência") +
  theme_minimal()
ggsave("Histograma_area.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


ggplot(rent99, aes(x = "", y = area)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  stat_summary(fun = mean, geom = "point",
               shape = 18, size = 4, color = "white") +
  labs(x = NULL, y = 'Área útil em metros quadrados (area)') +
  theme_minimal()
ggsave("Boxplot_area.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")

#*** Yearc***#
psych::describe(yearc)

summary(yearc)

ggplot(rent99 ,aes(x = yearc)) +
  geom_histogram(bins = 15, fill = "steelblue", color = "white") +
  labs(x = 'Ano de Construção', y = "Frequência") +
  theme_minimal()
ggsave("Histograma_ano.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


#*** Yearc***#
psych::describe(yearc)

summary(yearc)

ggplot(rent99 ,aes(x = yearc)) +
  geom_histogram(bins = 15, fill = "steelblue", color = "white") +
  labs(x = 'Ano de Construção', y = "Frequência") +
  theme_minimal()
ggsave("Histograma_yearc.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")



#*** Location ***#

ggplot(rent99, aes(x = location)) +
  geom_bar(fill = "steelblue", color = "white") +
  labs(x = "Qualidade da localização", y = "Frequência") +
  theme_minimal()

ggsave("Frequencia_location.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


#*** Location ***#
ggplot(rent99, aes(x = bath)) +
  geom_bar(fill = "steelblue", color = "white") +
  labs(x = "Qualidade do banheiro", y = "Frequência") +
  theme_minimal()

ggsave("Frequencia_bath.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


#*** Location ***#
ggplot(rent99, aes(x = kitchen)) +
  geom_bar(fill = "steelblue", color = "white") +
  labs(x = "Qualidade da cozinha", y = "Frequência") +
  theme_minimal()

ggsave("Frequencia_kitchen.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


#*** cheating ***#
ggplot(rent99, aes(x = cheating)) +
  geom_bar(fill = "steelblue", color = "white") +
  labs(x = "Presença de aquecimento central", y = "Frequência") +
  theme_minimal()

ggsave("Frequencia_cheating.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


#------------------------------------------------------------------------------#---- 
#                         Relação entre as Variáveis                           #
#------------------------------------------------------------------------------#----

#*** rent x yearc ***#

# ggplot(rent99, aes(x = yearc, y = rent, color = location)) +
#   geom_point(size = 2.5) +
#   labs(x = "Ano de Construção",
#        y = "valor do aluguel líquido mensal (rent)",
#        color = "Qualidade da Localização") +
#   theme_minimal()

ggplot(rent99, aes(x = yearc, y = rent, color = location)) +
  geom_jitter(height = 0.05, width = 0, alpha = 0.6, size = 2) +
  labs(x = "Ano de Construção",
       y = "valor do aluguel líquido mensal (rent)",
       color = "Qualidade da Localização") +
  theme_minimal()

ggsave("Dispersao_rent_yearc_location.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


# rent99 %>%
#   arrange(location == "3") %>% 
#   ggplot(aes(x = yearc, y = rent, color = location)) +
#   geom_jitter(height = 0.05, width = 0, size = 2,
#               aes(alpha = location == "3")) + # Mais opaco na categoria destacada
#   scale_color_manual(
#     values = c("1" = "grey80", "2" = "grey80", "3" = "firebrick"),
#     labels = c("1" = "Média", "2" = "Boa", "3" = "Excelente (Destaque)")
#   ) +
#   scale_alpha_manual(values = c("FALSE" = 0.3, "TRUE" = 0.9), guide = "none") +
#   labs(x = "Ano de Construção",
#        y = "Valor do aluguel líquido mensal (rent)",
#        color = "Qualidade da Localização") +
#   theme_minimal()

ggplot(rent99, aes(x = yearc, y = rent, color = bath)) +
  geom_jitter(height = 0.05, width = 0, alpha = 0.6, size = 2) +
  labs(x = "Ano de Construção",
       y = "valor do aluguel líquido mensal (rent)",
       color = "Qualidade do banheiro") +
  theme_minimal()

ggsave("Dispersao_rent_yearc_bath.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


ggplot(rent99, aes(x = yearc, y = rent, color = kitchen)) +
  geom_jitter(height = 0.05, width = 0, alpha = 0.6, size = 2) +
  labs(x = "Ano de Construção",
       y = "valor do aluguel líquido mensal (rent)",
       color = "Qualidade do banheiro") +
  theme_minimal()
ggsave("Dispersao_rent_yearc_kitchen.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


ggplot(rent99, aes(x = yearc, y = rent, color = cheating)) +
  geom_jitter(height = 0.05, width = 0, alpha = 0.6, size = 2) +
  labs(x = "Ano de Construção",
       y = "valor do aluguel líquido mensal (rent)",
       color = "Presença de aquecimento central") +
  theme_minimal()
ggsave("Dispersao_rent_yearc_cheating.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


#*** rent x area  ***#

ggplot(rent99, aes(x = area, y = rent, color = location)) +
  geom_jitter(height = 0.05, width = 0, alpha = 0.6, size = 2) +
  labs(x = "Área útil",
       y = "valor do aluguel líquido mensal (rent)",
       color = "Qualidade da Localização") +
  theme_minimal()
#Dispersão aumenta a medida que os a área útil aumenta
ggsave("Dispersao_rent_area_location.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


ggplot(rent99, aes(x = area, y = rent, color = bath)) +
  geom_jitter(height = 0.05, width = 0, alpha = 0.6, size = 2) +
  labs(x = "Área útil",
       y = "valor do aluguel líquido mensal (rent)",
       color = "Qualidade do banheiro") +
  theme_minimal()
ggsave("Dispersao_rent_area_bath.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


ggplot(rent99, aes(x = area, y = rent, color = kitchen)) +
  geom_jitter(height = 0.05, width = 0, alpha = 0.6, size = 2) +
  labs(x = "Área útil",
       y = "valor do aluguel líquido mensal (rent)",
       color = "Qualidade da cozinha") +
  theme_minimal()
ggsave("Dispersao_rent_area_kitchen.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


ggplot(rent99, aes(x = area, y = rent, color = cheating)) +
  geom_jitter(height = 0.05, width = 0, alpha = 0.6, size = 2) +
  labs(x = "Área útil",
       y = "valor do aluguel líquido mensal (rent)",
       color = "Presença de aquecimento central") +
  theme_minimal()
ggsave("Dispersao_rent_area_cheating.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")



#*** rent x location  ***#

ggplot(rent99, aes(x = location,
                   y = rent,
                   fill = location)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point",
               shape = 18, size = 3, color = "white") +
  labs(x = "Qualidade da localização",
       y = "Valor do aluguel líquido mensal",
       fill = "Qualidade da localização") +
  theme_minimal()+
  theme(legend.position = "none")
ggsave("Boxplot_location_rent.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")

#*** rent x bath  ***#

ggplot(rent99, aes(x = bath,
                   y = rent,
                   fill = bath)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point",
               shape = 18, size = 3, color = "white") +
  labs(x = "Qualidade do banheiro",
       y = "Valor do aluguel líquido mensal",
       fill = "Qualidade do banheiro") +
  theme_minimal()+
  theme(legend.position = "none")
ggsave("Boxplot_bath_rent.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


#*** rent x kitchen  ***#
ggplot(rent99, aes(x = kitchen,
                   y = rent,
                   fill = kitchen)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point",
               shape = 18, size = 3, color = "white") +
  labs(x = "Qualidade da cozinha",
       y = "Valor do aluguel líquido mensal",
       fill = "Qualidade da cozinha") +
  theme_minimal()+
  theme(legend.position = "none")
ggsave("Boxplot_kitchen_rent.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")


#*** rent x cheating  ***#
ggplot(rent99, aes(x = cheating,
                   y = rent,
                   fill = cheating)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point",
               shape = 18, size = 3, color = "white") +
  labs(x = "Presença de aquecimento central",
       y = "Valor do aluguel líquido mensal",
       fill = "Presença de aquecimento central") +
  theme_minimal()+
  theme(legend.position = "none")
ggsave("Boxplot_cheating_rent.pdf",path = caminho_Problema4, width = 158, height = 93, units = "mm")
