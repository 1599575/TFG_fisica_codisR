
###############################################################################
rm(list=ls())
###############################################################################


###############################################################################
# 1) LLIBRERIES
###############################################################################
required <- c("openxlsx","dplyr","tidyr","ggplot2",
              "nlme","lattice","performance","psych","patchwork","emmeans")

for(pkg in required){
  if(!requireNamespace(pkg, quietly = TRUE)){
    install.packages(pkg)
  }
}

library(openxlsx)
library(dplyr)
library(tidyr)
library(ggplot2)
library(nlme)
library(lattice)
library(performance)
library(psych)
library(patchwork)
library(emmeans)

###############################################################################
# 2) IMPORTACIÓ DE DADES
###############################################################################

file_path <- "/Users/victorroige/Desktop/TFG física/base_dades.xlsx"
raw <- read.xlsx(file_path, sheet = 1)

cat("\nColumnes detectades:\n")
print(names(raw))

###############################################################################
# 3) PREPROCESSAT: FACTORITZACIÓ I TIPUS DE VARIABLES
###############################################################################

data <- raw %>%
  mutate(
    pacient = as.factor(pacient),
    stma_verif = as.factor(stma_verif),      # Delta4+, Delta4PT, PD
    tolerancia = as.factor(tolerancia),      # 2%/2mm, 3%/3mm
    energia = as.factor(energia),            # 6, 6FFF
    rang_index = as.factor(rang_index),      # IM<2, 2<IM<2.5, 2.5<IM<3, 3<IM
    index_mod = as.numeric(index_mod),
    gamma_index = as.numeric(gamma_index),
    gamma_mean = as.numeric(gamma_mean)
  )

###############################################################################
# 4) DESCRIPCIÓ BÀSICA GAMMA INDEX I GAMMA MEAN
###############################################################################

cat("\nResum descriptiu general:\n")
print(psych::describe(data$gamma_index))
print(psych::describe(data$gamma_mean))

cat("\nDescriptiu gamma index per sistema i tolerància:\n")
print(data %>% group_by(stma_verif, tolerancia) %>%
        summarise(
          mean = mean(gamma_index, na.rm=TRUE),
          sd   = sd(gamma_index, na.rm=TRUE),
          n = n()
        ))

cat("\nDescriptiu gamma mean per sistema i tolerància:\n")
print(data %>% group_by(stma_verif, tolerancia) %>%
        summarise(
          mean = mean(gamma_mean, na.rm=TRUE),
          sd   = sd(gamma_mean, na.rm=TRUE),
          n = n()
        ))

###############################################################################
# 5) BOXPLOTS
###############################################################################

p1 <- ggplot(data, aes(x = stma_verif, y = gamma_index, fill = stma_verif)) +
  geom_boxplot() +
  facet_wrap(~ tolerancia, labeller = as_labeller(c('0' = "2%/2 mm", '1' = "3%/3 mm"))) +
  scale_x_discrete(labels = c("0" = "D4+", "1" = "D4PT", "2" = "PD")) +
  labs(title = "%GP per sistema i tolerància",
       x = "Sistema de verificació", y = "%GP") + theme_bw() + theme(text = element_text(size = 14),
                                                                     axis.title = element_text(size = 14),
                                                                     axis.text  = element_text(size = 12),
                                                                     strip.text = element_text(size = 13), legend.position = "none", axis.title.y = element_text(angle = 0, vjust = 0.5))

ggsave("GIvsSTMAiTOL.png", p1, width = 6, height = 5, dpi = 300)

p2 <- ggplot(data, aes(x = rang_index, y = gamma_index, fill = rang_index)) +
  geom_boxplot() +
  facet_wrap(~ tolerancia, labeller = as_labeller(c('0' = "2%/2 mm", '1' = "3%/3 mm"))) +
  scale_x_discrete(labels = c("0" = "IM<2", "1" = "2<IM<2,5", "2" = "2,5<IM<3", "3" = "3<IM")) +
  labs(title = "%GP per rang d’IM i tolerància",
       x = "Rang IM", y = "%GP") + theme_bw() + theme(text = element_text(size = 14),
                                                      axis.title = element_text(size = 14),
                                                      axis.text  = element_text(size = 12),
                                                      strip.text = element_text(size = 13), legend.position = "none", axis.title.y = element_text(angle = 0, vjust = 0.5), axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("GIvsIMiTOL.png", p2, width = 6, height = 5, dpi = 300)

p3 <- ggplot(data, aes(x = rang_index, y = gamma_index, fill = rang_index)) +
  geom_boxplot() +
  facet_wrap(~ stma_verif, labeller = as_labeller(c('0' = "D4+", '1' = "D4PT", '2' = "PD"))) +
  scale_x_discrete(labels = c("0" = "IM<2", "1" = "2<IM<2,5", "2" = "2,5<IM<3", "3" = "3<IM")) +
  labs(title = "%GP per rang d’IM i sistema",
       x = "Rang IM", y = "%GP") + theme_bw() + theme(text = element_text(size = 14),
                                                      axis.title = element_text(size = 14),
                                                      axis.text  = element_text(size = 12),
                                                      strip.text = element_text(size = 13), legend.position = "none", axis.title.y = element_text(angle = 0, vjust = 0.5), axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("GIvsIMiSTMA.png", p3, width = 6, height = 5, dpi = 300)

p4 <- ggplot(data, aes(x = stma_verif, y = gamma_mean, fill = stma_verif)) +
  geom_boxplot() +
  facet_wrap(~ tolerancia, labeller = as_labeller(c('0' = "2%/2 mm", '1' = "3%/3 mm"))) +
  scale_x_discrete(labels = c("0" = "D4+", "1" = "D4PT", "2" = "PD")) +
  labs(title = bquote(bar(Gamma) ~ "per sistema i tolerància"),
       x = "Sistema de verificació", y = bquote(bar(Gamma))) + theme_bw() + theme(text = element_text(size = 14),
                                                                                  axis.title = element_text(size = 14),
                                                                                  axis.text  = element_text(size = 12),
                                                                                  strip.text = element_text(size = 13), legend.position = "none", axis.title.y = element_text(angle = 0, vjust = 0.5))

ggsave("GMvsSTMAiTOL.png", p4, width = 6, height = 5, dpi = 300)

p5 <- ggplot(data, aes(x = rang_index, y = gamma_mean, fill = rang_index)) +
  geom_boxplot() +
  facet_wrap(~ tolerancia, labeller = as_labeller(c('0' = "2%/2 mm", '1' = "3%/3 mm"))) +
  scale_x_discrete(labels = c("0" = "IM<2", "1" = "2<IM<2,5", "2" = "2,5<IM<3", "3" = "3<IM")) +
  labs(title = bquote(bar(Gamma) ~ "per rang d’IM i tolerància"),
       x = "Rang IM", y = bquote(bar(Gamma))) + theme_bw() + theme(text = element_text(size = 14),
                                                                   axis.title = element_text(size = 14),
                                                                   axis.text  = element_text(size = 12),
                                                                   strip.text = element_text(size = 13), legend.position = "none", axis.title.y = element_text(angle = 0, vjust = 0.5), axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("GMvsIMiTOL.png", p5, width = 6, height = 5, dpi = 300)

p6 <- ggplot(data, aes(x = rang_index, y = gamma_mean, fill = rang_index)) +
  geom_boxplot() +
  facet_wrap(~ stma_verif, labeller = as_labeller(c('0' = "D4+", '1' = "D4PT", '2' = "PD"))) +
  scale_x_discrete(labels = c("0" = "IM<2", "1" = "2<IM<2,5", "2" = "2,5<IM<3", "3" = "3<IM")) +
  labs(title = bquote(bar(Gamma) ~ "per rang d’IM i sistema"),
       x = "Rang IM", y = bquote(bar(Gamma))) + theme_bw() + theme(text = element_text(size = 14),
                                                                   axis.title = element_text(size = 14),
                                                                   axis.text  = element_text(size = 12),
                                                                   strip.text = element_text(size = 13), legend.position = "none", axis.title.y = element_text(angle = 0, vjust = 0.5), axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("GMvsIMiSTMA.png", p6, width = 6, height = 5, dpi = 300)


###############################################################################
# 6) MODEL AMB INTERACCIÓ SISTEMA × TOLERÀNCIA PEL GAMMA INDEX
###############################################################################

model_gammaindex <- lme(
  gamma_index ~ index_mod + energia + stma_verif * tolerancia,
  random = ~1 | pacient,
  data = data,
  method = "REML"
)

summary(model_gammaindex)

# Intervals de confiança del 95%
ic_gammaindex <- intervals(
  model_gammaindex,
  level = 0.95,
  which = "fixed"
)$fixed %>%
  as.data.frame() %>%
  tibble::rownames_to_column("Efecte") %>%
  transmute(
    Efecte = Efecte,
    IC_inf = round(lower, 2),
    IC_sup = round(upper, 2)
  )

# Taula coeficients amb IC
taula1_gammaindex <- summary(model_gammaindex)$tTable %>%
  as.data.frame() %>%
  tibble::rownames_to_column("Efecte") %>%
  transmute(
    Efecte = Efecte,
    Beta = round(Value, 2),
    IC_95 = paste0("[", ic_gammaindex$IC_inf, ", ", ic_gammaindex$IC_sup, "]"),
    `p-valor` = ifelse(`p-value` < 0.001, "< 0.001", round(`p-value`, 3))
  )

print(taula1_gammaindex)

#Taula comprativa entre sistemes
emm <- emmeans(
  model_gammaindex,
  ~ stma_verif | tolerancia
)

contrastos <- contrast(emm, method = "pairwise", adjust = "tukey")

taula2_gammaindex <- summary(
  contrastos,
  infer = c(TRUE, TRUE),  # IC + p-valor
  level = 0.95
) %>%
  as.data.frame() %>%
  transmute(
    Tolerancia = tolerancia,
    Comparacio = contrast,
    Beta = round(estimate, 2),
    IC_95 = paste0("[", round(lower.CL, 2), ", ", round(upper.CL, 2), "]"),
    `p-valor` = ifelse(p.value < 0.001, "< 0.001", round(p.value, 3))
  )

print(taula2_gammaindex)


###############################################################################
# 6) MODEL AMB INTERACCIÓ SISTEMA × TOLERÀNCIA PEL GAMMA MEAN
###############################################################################

model_gammamean <- lme(
  gamma_mean ~ index_mod + energia + stma_verif * tolerancia,
  random = ~1 | pacient,
  data = data,
  method = "REML"
)

summary(model_gammamean)

# Intervals de confiança del 95%
ic_gammamean <- intervals(
  model_gammamean,
  level = 0.95,
  which = "fixed"
)$fixed %>%
  as.data.frame() %>%
  tibble::rownames_to_column("Efecte") %>%
  transmute(
    Efecte = Efecte,
    IC_inf = round(lower, 2),
    IC_sup = round(upper, 2)
  )

# Taula coeficients amb IC
taula1_gammamean <- summary(model_gammamean)$tTable %>%
  as.data.frame() %>%
  tibble::rownames_to_column("Efecte") %>%
  transmute(
    Efecte = Efecte,
    Beta = round(Value, 2),
    IC_95 = paste0("[", ic_gammamean$IC_inf, ", ", ic_gammamean$IC_sup, "]"),
    `p-valor` = ifelse(`p-value` < 0.001, "< 0.001", round(`p-value`, 3))
  )

print(taula1_gammamean)

#Taula comprativa entre sistemes
emm2 <- emmeans(
  model_gammamean,
  ~ stma_verif | tolerancia
)

contrastos2 <- contrast(emm2, method = "pairwise", adjust = "tukey")

taula2_gammamean <- summary(
  contrastos2,
  infer = c(TRUE, TRUE),  # IC + p-valor
  level = 0.95
) %>%
  as.data.frame() %>%
  transmute(
    Tolerancia = tolerancia,
    Comparacio = contrast,
    Beta = round(estimate, 2),
    IC_95 = paste0("[", round(lower.CL, 2), ", ", round(upper.CL, 2), "]"),
    `p-valor` = ifelse(p.value < 0.001, "< 0.001", round(p.value, 3))
  )

print(taula2_gammamean)

###############################################################################
# FI DE L’ANÀLISI
###############################################################################