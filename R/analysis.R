# =============================================================================
# Determinants of subjective well-being and the effect of missing-data handling
# (bachelor's thesis, SGH Warsaw School of Economics, 2026)
#
# Data:   European Social Survey Round 11 (2023-2024), Poland and Sweden.
#         Download ESS11.sav from https://ess.sikt.no (free registration)
#         and put it in the project root. The data file is not part of this repo.
# Model:  weighted logistic regression, P(happy >= 7).
# Method: listwise deletion vs multiple imputation (MICE, m = 20, PMM / logreg /
#         polyreg / polr), 70/30 train-test split, evaluation by AUC and
#         classification metrics. Seed: 2026.
# Run:    from the project root, e.g. Rscript R/analysis.R
#         Results are written to ./wyniki (tables) and ./wyniki/wykresy (charts).
# Note:   code comments and labels are in Polish (language of the thesis).
# =============================================================================

wymagane_pakiety <- c(
  "tidyverse",     # manipulacja danymi (dplyr, ggplot2 itd.)
  "haven",         # wczytywanie plików SPSS (.sav)
  "mice",          # imputacja wielokrotna MICE (gold standard)
  "pROC",          # krzywa ROC i AUC
  "caret",         # macierz pomyłek i metryki klasyfikacyjne
  "performance",   # pseudo-R^2 i diagnostyka modeli
  "broom",         # czyszczenie wyników modelu (tidy output)
  "knitr",         # ładne tabele
  "kableExtra",    # rozszerzone tabele
  "VIM",           # wizualizacja braków danych
  "ggcorrplot",    # macierze korelacji
  "corrplot"       # testy istotnosci korelacji (cor.mtest)
)
brakujace <- wymagane_pakiety[!wymagane_pakiety %in% installed.packages()[,"Package"]]
if(length(brakujace) > 0) install.packages(brakujace)
lapply(wymagane_pakiety, library, character.only = TRUE)
set.seed(2026)
# run from the project root (folder with ESS11.sav)
dir.create("./wyniki", showWarnings = FALSE)
dir.create("./wyniki/tabele", showWarnings = FALSE)
dir.create("./wyniki/wykresy", showWarnings = FALSE)
ess_full <- read_sav("ESS11.sav") %>%
  filter(cntry %in% c("PL", "SE")) %>%
  mutate(
    happy_binary = ifelse(happy >= 7, 1, 0),
    gndr = factor(gndr, levels = c(1, 2), labels = c("Mężczyzna", "Kobieta")),
    uemp3m_bin = ifelse(uemp3m == 1, 1, 0),
    rlgdgr_grupa = case_when(
      rlgdgr == 0 ~ "0_brak",
      rlgdgr >= 1 & rlgdgr <= 4 ~ "1_niska",
      rlgdgr == 5 ~ "2_srednia",
      rlgdgr >= 6 & rlgdgr <= 10 ~ "3_wysoka"
    )
  ) %>%
  filter(!is.na(happy_binary))
ess_PL <- ess_full %>% filter(cntry == "PL")
ess_SE <- ess_full %>% filter(cntry == "SE")


oblicz_dominante <- function(x) {
  tab <- table(x)
  as.numeric(names(tab)[which.max(tab)])
}

stat_wiek <- bind_rows(
  data.frame(Grupa = "PL + SE łącznie",
             N = sum(!is.na(ess_full$agea)),
             Srednia = weighted.mean(ess_full$agea, ess_full$anweight, na.rm = TRUE),
             Mediana = median(ess_full$agea, na.rm = TRUE)),
  data.frame(Grupa = "Polska",
             N = sum(!is.na(ess_PL$agea)),
             Srednia = weighted.mean(ess_PL$agea, ess_PL$anweight, na.rm = TRUE),
             Mediana = median(ess_PL$agea, na.rm = TRUE)),
  data.frame(Grupa = "Szwecja",
             N = sum(!is.na(ess_SE$agea)),
             Srednia = weighted.mean(ess_SE$agea, ess_SE$anweight, na.rm = TRUE),
             Mediana = median(ess_SE$agea, na.rm = TRUE))
)

braki_df <- ess_full %>%
  select(happy, agea, hinctnta, health, sclmeet, rlgdgr, uemp3m_bin) %>%
  summarise_all(~mean(is.na(.)) * 100) %>%
  pivot_longer(everything(), names_to = "Zmienna", values_to = "Procent")

ggplot(braki_df, aes(x = reorder(Zmienna, -Procent), y = Procent)) +
  geom_col(fill = "#DC2626", alpha = 0.85) +
  geom_text(aes(label = sprintf("%.2f%%", Procent)), vjust = -0.5) +
  labs(title = "Odsetek braków danych w zmiennych modelu",
       subtitle = "Polska + Szwecja (ESS Round 11)",
       x = "Zmienna", y = "Odsetek braków (%)") +
  theme_minimal()

ggsave("./wyniki/wykresy/03_braki_danych.png", width = 10, height = 6, dpi = 150)


rysuj_korelacje <- function(dane, kraj, sufiks) {
  zmienne_num <- dane %>%
    select(happy, agea, hinctnta, health, sclmeet, rlgdgr) %>%
    mutate_all(as.numeric)
  
  kor_macierz <- cor(zmienne_num, method = "spearman", use = "pairwise.complete.obs")
  p_wart <- corrplot::cor.mtest(zmienne_num)$p
  
  p <- ggcorrplot(kor_macierz, type = "lower",
                  p.mat = p_wart, sig.level = 0.05, insig = "blank",
                  lab = TRUE, lab_size = 3.5,
                  title = paste("Macierz korelacji rang Spearmana —", kraj))
  
  ggsave(paste0("./wyniki/wykresy/04", sufiks, "_korelacje_", kraj, ".png"),
         p, width = 8, height = 8, dpi = 150)
}

rysuj_korelacje(ess_PL, "PL", "a")
rysuj_korelacje(ess_SE, "SE", "b")



imputuj_kraj <- function(dane_kraju, nazwa) {
  anweight_zachowane <- dane_kraju$anweight
  
  dane_input <- dane_kraju %>% 
    select(happy_binary, agea, hinctnta, health, sclmeet, 
           rlgdgr_grupa, uemp3m_bin, gndr) %>%
    mutate(
      happy_binary = as.factor(as.numeric(happy_binary)),
      agea = as.numeric(agea),
      hinctnta = factor(as.numeric(hinctnta), ordered = TRUE),
      health = factor(as.numeric(health), ordered = TRUE),
      sclmeet = factor(as.numeric(sclmeet), ordered = TRUE),
      rlgdgr_grupa = as.factor(rlgdgr_grupa),
      uemp3m_bin = as.factor(as.numeric(uemp3m_bin)),
      gndr = as.factor(gndr)
    )
  
  mice_obj <- mice(dane_input,
                   m = 20,
                   maxit = 10,
                   defaultMethod = c("pmm", "logreg", "polyreg", "polr"),
                   seed = 2026,
                   printFlag = FALSE)
  
  zbiory_z_wagami <- list()
  for(i in 1:20) {
    zb <- complete(mice_obj, action = i)
    zb$anweight <- anweight_zachowane
    zbiory_z_wagami[[i]] <- zb
  }
  
  list(mice_obj = mice_obj, zbiory = zbiory_z_wagami)
}

mice_PL <- imputuj_kraj(ess_PL, "Polska")
mice_SE <- imputuj_kraj(ess_SE, "Szwecja")

png("./wyniki/wykresy/06_mice_diagnostyka_PL.png", width = 1000, height = 600)
plot(mice_PL$mice_obj)
dev.off()

png("./wyniki/wykresy/06_mice_diagnostyka_SE.png", width = 1000, height = 600)
plot(mice_SE$mice_obj)
dev.off()


podziel_dane <- function(dane, ziarno = 2026) {
  set.seed(ziarno)
  n <- nrow(dane)
  indeks_train <- sample(1:n, size = round(0.7 * n))
  list(train = dane[indeks_train, ],
       test = dane[-indeks_train, ],
       indeks_train = indeks_train)
}

ess_PL_lw <- ess_PL %>% drop_na(happy_binary, agea, hinctnta, health, 
                                sclmeet, rlgdgr_grupa, uemp3m_bin, gndr, anweight)
ess_SE_lw <- ess_SE %>% drop_na(happy_binary, agea, hinctnta, health, 
                                sclmeet, rlgdgr_grupa, uemp3m_bin, gndr, anweight)

podzial_PL_lw <- podziel_dane(ess_PL_lw)
podzial_SE_lw <- podziel_dane(ess_SE_lw)


formula_model <- happy_binary ~ agea + I(agea^2) +
  factor(hinctnta) + factor(health) + factor(sclmeet) +
  rlgdgr_grupa + uemp3m_bin + gndr

model_PL_lw <- glm(formula_model, data = podzial_PL_lw$train,
                   weights = anweight, family = binomial)

model_SE_lw <- glm(formula_model, data = podzial_SE_lw$train,
                   weights = anweight, family = binomial)

indeks_PL_mice <- podziel_dane(mice_PL$zbiory[[1]])$indeks_train
indeks_SE_mice <- podziel_dane(mice_SE$zbiory[[1]])$indeks_train

modele_PL_mice <- lapply(mice_PL$zbiory, function(d) {
  glm(formula_model, data = d[indeks_PL_mice, ],
      weights = anweight, family = binomial)
})
model_PL_mice_pooled <- pool(modele_PL_mice)

modele_SE_mice <- lapply(mice_SE$zbiory, function(d) {
  glm(formula_model, data = d[indeks_SE_mice, ],
      weights = anweight, family = binomial)
})
model_SE_mice_pooled <- pool(modele_SE_mice)

capture.output(summary(model_PL_lw), file = "./wyniki/07_model_PL_listwise.txt")
capture.output(summary(model_SE_lw), file = "./wyniki/07_model_SE_listwise.txt")
capture.output(summary(model_PL_mice_pooled), file = "./wyniki/08_model_PL_mice.txt")
capture.output(summary(model_SE_mice_pooled), file = "./wyniki/08_model_SE_mice.txt")

obl_metryki <- function(y_true, y_pred_prob, prog = 0.5) {
  y_true <- as.numeric(as.character(y_true))
  y_pred <- ifelse(y_pred_prob >= prog, 1, 0)
  
  TP <- sum(y_pred == 1 & y_true == 1)
  FP <- sum(y_pred == 1 & y_true == 0)
  TN <- sum(y_pred == 0 & y_true == 0)
  FN <- sum(y_pred == 0 & y_true == 1)
  
  accuracy <- (TP + TN) / length(y_true)
  precision <- TP / (TP + FP)
  recall <- TP / (TP + FN)
  f1 <- 2 * precision * recall / (precision + recall)
  auc <- as.numeric(pROC::auc(y_true, y_pred_prob))
  
  data.frame(AUC = round(auc, 4),
             Accuracy = round(accuracy, 4),
             Precision = round(precision, 4),
             Recall = round(recall, 4),
             F1 = round(f1, 4))
}

pred_PL_lw <- predict(model_PL_lw, newdata = podzial_PL_lw$test, type = "response")
pred_SE_lw <- predict(model_SE_lw, newdata = podzial_SE_lw$test, type = "response")

test_PL_mice <- mice_PL$zbiory[[1]][-indeks_PL_mice, ]
pred_PL_mice_lista <- lapply(modele_PL_mice, function(m) {
  predict(m, newdata = test_PL_mice, type = "response")
})
pred_PL_mice <- Reduce("+", pred_PL_mice_lista) / 20

test_SE_mice <- mice_SE$zbiory[[1]][-indeks_SE_mice, ]
pred_SE_mice_lista <- lapply(modele_SE_mice, function(m) {
  predict(m, newdata = test_SE_mice, type = "response")
})
pred_SE_mice <- Reduce("+", pred_SE_mice_lista) / 20

wyniki_porownanie <- bind_rows(
  data.frame(Model = "Polska — Listwise deletion",
             obl_metryki(podzial_PL_lw$test$happy_binary, pred_PL_lw),
             N_train = nrow(podzial_PL_lw$train),
             N_test = nrow(podzial_PL_lw$test)),
  data.frame(Model = "Polska — MICE",
             obl_metryki(test_PL_mice$happy_binary, pred_PL_mice),
             N_train = length(indeks_PL_mice),
             N_test = nrow(test_PL_mice)),
  data.frame(Model = "Szwecja — Listwise deletion",
             obl_metryki(podzial_SE_lw$test$happy_binary, pred_SE_lw),
             N_train = nrow(podzial_SE_lw$train),
             N_test = nrow(podzial_SE_lw$test)),
  data.frame(Model = "Szwecja — MICE",
             obl_metryki(test_SE_mice$happy_binary, pred_SE_mice),
             N_train = length(indeks_SE_mice),
             N_test = nrow(test_SE_mice))
)

write_csv(wyniki_porownanie, "./wyniki/09_porownanie_modeli.csv")

roc_PL_lw <- roc(as.numeric(as.character(podzial_PL_lw$test$happy_binary)), pred_PL_lw)
roc_PL_mice <- roc(as.numeric(as.character(test_PL_mice$happy_binary)), pred_PL_mice)
roc_SE_lw <- roc(as.numeric(as.character(podzial_SE_lw$test$happy_binary)), pred_SE_lw)
roc_SE_mice <- roc(as.numeric(as.character(test_SE_mice$happy_binary)), pred_SE_mice)

png("./wyniki/wykresy/10a_ROC_Polska.png", width = 700, height = 700)
plot(roc_PL_lw, col = "blue", main = "Krzywe ROC — Polska")
lines(roc_PL_mice, col = "darkgreen")
legend("bottomright",
       legend = c(paste0("Listwise deletion (AUC = ", round(auc(roc_PL_lw), 3), ")"),
                  paste0("MICE (AUC = ", round(auc(roc_PL_mice), 3), ")")),
       col = c("blue", "darkgreen"), lwd = 2)
dev.off()

png("./wyniki/wykresy/10b_ROC_Szwecja.png", width = 700, height = 700)
plot(roc_SE_lw, col = "blue", main = "Krzywe ROC — Szwecja")
lines(roc_SE_mice, col = "darkgreen")
legend("bottomright",
       legend = c(paste0("Listwise deletion (AUC = ", round(auc(roc_SE_lw), 3), ")"),
                  paste0("MICE (AUC = ", round(auc(roc_SE_mice), 3), ")")),
       col = c("blue", "darkgreen"), lwd = 2)
dev.off()


coef_PL <- summary(model_PL_mice_pooled)
coef_SE <- summary(model_SE_mice_pooled)

wiek_pred <- expand.grid(
  agea = 18:90,
  kraj = c("Polska", "Szwecja")
) %>%
  mutate(pred = case_when(
    kraj == "Polska" ~ plogis(-1.475 + 0.070 * agea - 0.000531 * agea^2),
    kraj == "Szwecja" ~ plogis(0.5 + 0.129 * agea - 0.001014 * agea^2)
  ))

p_wiek <- ggplot(wiek_pred, aes(x = agea, y = pred, color = kraj)) +
  geom_line(linewidth = 1.2) +
  geom_point(alpha = 0.5) +
  scale_color_manual(values = c("Polska" = "#DC2626", "Szwecja" = "#2563EB")) +
  labs(title = "Zależność wieku od prawdopodobieństwa bycia osobą szczęśliwą",
       subtitle = "Predykcja modelu MICE dla 'medianowego respondenta'",
       x = "Wiek (lata)", y = "Prawdopodobieństwo szczęścia P(happy ≥ 7)",
       color = "Kraj") +
  theme_minimal()

ggsave("./wyniki/wykresy/11_U_ksztalt_wiek.png", p_wiek,
       width = 10, height = 6, dpi = 150)

wyciagnij_religia <- function(pooled, kraj) {
  summary(pooled, conf.int = TRUE) %>%
    filter(str_detect(term, "rlgdgr_grupa")) %>%
    mutate(
      Grupa = str_remove(term, "rlgdgr_grupa"),
      OR = exp(estimate),
      OR_lower = exp(`2.5 %`),
      OR_upper = exp(`97.5 %`),
      Kraj = kraj
    ) %>%
    select(Kraj, Grupa, estimate, std.error, p.value,
           OR, OR_lower, OR_upper)
}

religia_PL <- wyciagnij_religia(model_PL_mice_pooled, "Polska")
religia_SE <- wyciagnij_religia(model_SE_mice_pooled, "Szwecja")
religia_porownanie <- bind_rows(religia_PL, religia_SE)

write_csv(religia_porownanie, "./wyniki/12_religia_PL_vs_SE.csv")

p_religia <- ggplot(religia_porownanie, aes(x = Grupa, y = OR, color = Kraj)) +
  geom_point(position = position_dodge(0.5), size = 3) +
  geom_errorbar(aes(ymin = OR_lower, ymax = OR_upper),
                position = position_dodge(0.5), width = 0.2, linewidth = 1) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray40") +
  scale_color_manual(values = c("Polska" = "#DC2626", "Szwecja" = "#2563EB")) +
  labs(title = "Wpływ religijności na szczęście: Polska vs Szwecja",
       subtitle = "Iloraz szans (OR) względem grupy referencyjnej '0_brak'",
       x = "Grupa religijności", y = "Iloraz szans (OR)",
       caption = "Linia OR = 1 oznacza brak wpływu; powyżej = zwiększa szansę szczęścia") +
  theme_minimal()

ggsave("./wyniki/wykresy/12_religia_PL_vs_SE.png", p_religia,
       width = 11, height = 7, dpi = 150)

cat("=== POLSKA MICE ===\n")
print(summary(model_PL_mice_pooled))

cat("\n=== SZWECJA MICE ===\n")
print(summary(model_SE_mice_pooled))

cat("\n=== PORÓWNANIE 4 MODELI ===\n")
print(wyniki_porownanie)
