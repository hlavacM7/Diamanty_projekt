#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| filename: 'Načtení knihoven'
#| warning: false
#| message: false
library(tidyverse)
library(car)      
library(broom)    
library(knitr)    
library(ggplot2)
library(gridExtra)
library(corrplot)
library(GGally)
#
#
#
#
#
#| filename: 'Načtení dat a odtranění nesmyslných hodnot'
df <- read.csv("Diamonds_Prices2022.csv")
df$X <- NULL


df_clean <- df %>% 
  filter(x > 0 & y > 0 & z > 0, y < 20 & z < 20)

# Kontrola rozměrů po vyčištění
cat("Původní počet řádků:", nrow(df), "\n")
cat("Počet řádků po vyčištění:", nrow(df_clean), "\n")
#
#
#
#| filename: 'Převedení kategorických proměnných na faktory'
df_clean$cut <- factor(df_clean$cut, 
                       levels = c("Fair", "Good", "Very Good", "Premium", "Ideal"), 
                       ordered = FALSE)

df_clean$color <- factor(df_clean$color, 
                         levels = c("J", "I", "H", "G", "F", "E", "D"), 
                         ordered = FALSE)

df_clean$clarity <- factor(df_clean$clarity, 
                           levels = c("I1", "SI2", "SI1", "VS2", "VS1", "VVS2", "VVS1", "IF"), 
                           ordered = FALSE)
#
#
#
#| filename: 'finální kontrola a samplování (kvůli renderingu)'
str(df_clean)
summary(df_clean)
eda_data <- df_clean |> sample_n(5000)
#
#
#
#
#
#| filename: 'Cena ~ Hmotnost'
ggplot(eda_data, aes(x = carat, y = price, color = cut)) +
  geom_point(alpha = 0.2, size = 1) +
  geom_smooth(method = "loess", se = FALSE, color = "black") +
  theme_minimal() +
  labs(
    title = "Závislost ceny na hmotnosti diamantu",
    subtitle = "Vztah ",
    x = "Hmotnost (karáty)",
    y = "Cena (USD)",
    color = "Brus (cut)"
  )

ggplot(eda_data, aes(x = carat, y = price)) +
  geom_point(alpha = 0.2, color = "dodgerblue4") +
  geom_smooth(method = "loess", color = "red") +
  theme_minimal() +
  labs(title = "Závislost ceny na váze", x = "Váha", y = "Cena ($)")
#
#
#
#| filename: 'Histogram ceny'
ggplot(df_clean, aes(x = price)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "white") +
  theme_minimal() +
  labs(title = "Distribuce ceny", x = "Cena ($)", y = "Počet")
#
#
#
#| filename: 'Log-Log Cena ~ hmotnost'
ggplot(eda_data, aes(x = log(carat), y = log(price))) +
  geom_point(alpha = 0.2, color = "forestgreen") +
  geom_smooth(method = "lm", color = "red") +
  theme_minimal() +
  labs(title = "Log-Log vztah: Karáty vs Cena", x = "log(Karáty)", y = "log(Cena)")
#
#
#
#
#
#| filename: 'Cena ~ kvalita řezu'
ggplot(df_clean, aes(x = cut, y = price, fill = cut)) +
  geom_boxplot(alpha = 0.5) +
  theme_minimal() +
  theme(axis.text = element_text(size = 14, face = "bold"), legend.position = "none") +
  labs(title = "Cena podle kvality řezu (Cut)", x = "Kvalita řezu", y = "Cena ($)")
#
#
#
#| filename: 'Cena ~ stupeň zabarvení'
ggplot(data=df_clean, aes(x = color, y = price, fill = color)) +
  geom_boxplot(alpha = 0.5) +
  theme_minimal() +
  theme(axis.text = element_text(size = 14, face = "bold"), legend.position = "none") +
  labs(title = "Cena podle stupně zabarvení (Color)", x = "Stupeň zabarvení", y = "Cena ($)")
#
#
#
#
#
#
#
#
#
#| filename: 'Hmotnost ~ zabarvení'
ggplot(df_clean, aes(x = color, y = carat, fill = color)) +
  geom_boxplot(alpha = 0.5) +
  theme_minimal() +
  theme(axis.text = element_text(size = 14, face = "bold"), legend.position = "none") +
  labs(title = "Váha podle zabarvení", x = "Stupeň zabarvení", y = "Váha diamantu (Carat)")
#
#
#
#
#
#| filename: 'Cena ~ čirost'
ggplot(data=df_clean, aes(x = clarity, y = price, fill = clarity)) +
  geom_boxplot(alpha = 0.5) +
  theme_minimal() + 
  theme(axis.text = element_text(size = 14, face = "bold"), legend.position = "none") +
  labs(title = "Cena podle čirosti (Clarity)", x = "Stupeň čirosti", y = "Cena ($)")
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| filename: 'Korelační matice'
num_vars <- df_clean %>% select(carat, depth, table, price, x, y, z)
cor_matrix <- cor(num_vars)

# Vykreslení korelačního diagramu
corrplot(cor_matrix, method = "color", type = "upper", 
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         number.cex = 0.7, col = colorRampPalette(c("steelblue", "lightblue", "white", "orange", "red"))(200), title = "Korelační matice numerických proměnných", mar = c(0,0,1,0))
#
#
#
#| filename: 'Pairplot všech proměnných'
pairplot_data <- df_clean |> sample_n(1000) |> select(price, carat, clarity, table, x, y, z)
ggpairs(pairplot_data, columns=c("price", "carat", "table", "x", "y", "z"),
        upper = list(continuous = wrap("points", alpha = 0.2, size = 0.6, color = "navy")),
        lower = list(continuous = wrap("points", alpha = 0.2, size = 0.6, color = "navy")),
        diag = list(continuous = wrap("densityDiag", alpha = 0.3, color = "steelblue"))) +
  theme_minimal() +
  theme(strip.text = element_text(size = 14, face = "bold"), axis.text = element_text(size = 9)) + 
  labs(title = "Pairplot numerických proměnných")
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
m1_lin <- lm(price ~ carat + depth + table + cut + color + clarity + x + y + z, data = df_clean)
m2_log_simple <- lm(log(price) ~ log(carat), data = df_clean)
m3_log_4c <- lm(log(price) ~ log(carat) + cut + color + clarity, data = df_clean)
m4_log_full <- lm(log(price) ~ log(carat) + cut + color + clarity + depth + table, data = df_clean)
m5_log_int <- lm(log(price) ~ log(carat) * clarity + cut + color, data = df_clean)
#
#
#
#
#
#
#
# Funkce pro výpočet RMSE v USD (u log modelů se zpětnou transformací exp)
calc_rmse_usd <- function(model, is_log = TRUE) {
  preds <- if (is_log) exp(predict(model)) else predict(model)
  sqrt(mean((df_clean$price - preds)^2))
}

porovnani <- tibble(
  Model = c("M1: Lineární (vše)", "M2: Log-Log (jen carat)", "M3: Log-Log (4C)", 
            "M4: Log-Log (4C + depth, table)", "M5: Log-Log (4C + interakce)"),
  Adj_R2 = c(summary(m1_lin)$adj.r.squared, summary(m2_log_simple)$adj.r.squared,
             summary(m3_log_4c)$adj.r.squared, summary(m4_log_full)$adj.r.squared,
             summary(m5_log_int)$adj.r.squared),
  AIC = c(NA, AIC(m2_log_simple), AIC(m3_log_4c), AIC(m4_log_full), AIC(m5_log_int)),
  BIC = c(NA, BIC(m2_log_simple), BIC(m3_log_4c), BIC(m4_log_full), BIC(m5_log_int)),
  RMSE_USD = c(calc_rmse_usd(m1_lin, FALSE), calc_rmse_usd(m2_log_simple, TRUE),
               calc_rmse_usd(m3_log_4c, TRUE), calc_rmse_usd(m4_log_full, TRUE),
               calc_rmse_usd(m5_log_int, TRUE))
)

kable(porovnani, digits = 4, caption = "Porovnání kandidátních regresních modelů")
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| filename: 'Celková významnost proměnných v modelu'
Anova(m3_log_4c, type = "II")
#
#
#
#| filename: 'Přehled koeficientů, p-hodnot a 95% intervalů spolehlivosti'
coef_table <- tidy(m3_log_4c, conf.int = TRUE) %>%
  mutate(
    # Přibližná procentuální změna ceny (pro faktory přesně: (exp(beta) - 1) * 100)
    pct_effect = ifelse(term == "log(carat)", estimate, (exp(estimate) - 1) * 100)
  )

kable(coef_table %>% select(term, estimate, std.error, conf.low, conf.high, p.value, pct_effect),
      digits = 4, caption = "Odhady parametrů a 95% intervaly spolehlivosti pro Model 3")
#
#
#
#
#
#
#
#
#
#
#
#
#
#| filename: 'Konstrukce CB a PB'
#| fig-width: 8
#| fig-height: 5
#| warning: false

# Vytvoření mřížky hodnot pro predikci
grid_data <- tibble(
  carat = seq(0.25, 2.5, length.out = 200),
  cut = factor("Ideal", levels = levels(df_clean$cut)),
  color = factor("G", levels = levels(df_clean$color)),
  clarity = factor("VS2", levels = levels(df_clean$clarity))
)

# Výpočet pásů spolehlivosti (confidence) a predikčních intervalů (prediction)
conf_int <- predict(m3_log_4c, newdata = grid_data, interval = "confidence", level = 0.95)
pred_int <- predict(m3_log_4c, newdata = grid_data, interval = "prediction", level = 0.95)

plot_df <- grid_data %>%
  mutate(
    fit_usd = exp(conf_int[, "fit"]),
    ci_low_usd = exp(conf_int[, "lwr"]),
    ci_high_usd = exp(conf_int[, "upr"]),
    pi_low_usd = exp(pred_int[, "lwr"]),
    pi_high_usd = exp(pred_int[, "upr"])
  )

# Skutečná pozorování odpovídající zafixované kategorii
obs_subset <- df_clean %>%
  filter(cut == "Ideal", color == "G", clarity == "VS2", carat <= 2.5)

# Graf na původní škále (USD)
ggplot(plot_df, aes(x = carat, y = fit_usd)) +
  geom_point(data = obs_subset, aes(x = carat, y = price), alpha = 0.25, color = "gray40", size = 1) +
  geom_ribbon(aes(ymin = pi_low_usd, ymax = pi_high_usd, fill = "95% Predikční interval"), alpha = 0.2) +
  geom_ribbon(aes(ymin = ci_low_usd, ymax = ci_high_usd, fill = "95% Pás spolehlivosti"), alpha = 0.6) +
  geom_line(color = "dark green", linewidth = 0.8) +
  scale_fill_manual(values = c("95% Predikční interval" = "steelblue", "95% Pás spolehlivosti" = "firebrick")) +
  scale_y_continuous(labels = function(x) paste0(format(round(x), big.mark = " ", trim = TRUE), " $")) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  ) +
  labs(
    title = "Predikce ceny podle hmotnosti (Carat)",
    subtitle = "Profil: Cut = Ideal, Color = G, Clarity = VS2",
    x = "Hmotnost (karáty)",
    y = "Cena (USD)",
    fill = NULL
  )
#
#
#
#| filename: 'Detailní pohledy na CB a PB'
#| fig-width: 8
#| fig-height: 4.5
#| warning: false
ggplot(plot_df, aes(x = carat, y = fit_usd)) +
  geom_point(data = obs_subset, aes(x = carat, y = price), alpha = 0.25, color = "gray40", size = 1) +
  geom_ribbon(aes(ymin = pi_low_usd, ymax = pi_high_usd, fill = "95% Predikční interval"), alpha = 0.15) +
  geom_ribbon(aes(ymin = ci_low_usd, ymax = ci_high_usd, fill = "95% Pás spolehlivosti"), alpha = 0.65) +
  geom_line(color = "darkgreen", linewidth = 0.8) +
  coord_cartesian(xlim = c(1, 1.2), ylim = c(5000, 8000)) +
  scale_fill_manual(values = c("95% Predikční interval" = "steelblue", "95% Pás spolehlivosti" = "firebrick")) +
  scale_y_continuous(labels = function(x) paste0(format(round(x), big.mark = " ", trim = TRUE), " $")) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  ) +
  labs(
    title = "Detail pásu spolehlivosti",
    subtitle = "Přiblíženo na oblast kolem 1.1 karátů (Cut = Ideal, Color = G, Clarity = VS2)",
    x = "Hmotnost (karáty)",
    y = "Cena (USD)",
    fill = NULL
  )
#
#
#
#
#
#| fig-width: 8
#| fig-height: 5
#| warning: false

plot_cat_single <- function(var_name, title_text, x_label) {
  lvls <- levels(df_clean[[var_name]])
  
  new_data <- data.frame(
    carat = rep(1.0, length(lvls)),
    cut = factor(rep("Ideal", length(lvls)), levels = levels(df_clean$cut)),
    color = factor(rep("G", length(lvls)), levels = levels(df_clean$color)),
    clarity = factor(rep("VS2", length(lvls)), levels = levels(df_clean$clarity))
  )
  new_data[[var_name]] <- factor(lvls, levels = lvls)
  
  ci <- exp(predict(m3_log_4c, newdata = new_data, interval = "confidence", level = 0.95))
  pi <- exp(predict(m3_log_4c, newdata = new_data, interval = "prediction", level = 0.95))
  
  cat_plot_df <- data.frame(
    kategorie = factor(lvls, levels = lvls),
    fit = ci[, "fit"],
    ci_lwr = ci[, "lwr"],
    ci_upr = ci[, "upr"],
    pi_lwr = pi[, "lwr"],
    pi_upr = pi[, "upr"]
  )
  
  ggplot(cat_plot_df, aes(x = kategorie, y = fit)) +
    geom_errorbar(aes(ymin = pi_lwr, ymax = pi_upr, color = "95% Predikční interval"),
                  width = 0.25, linewidth = 1.1, alpha = 0.75) +
    geom_errorbar(aes(ymin = ci_lwr, ymax = ci_upr, color = "95% Interval spolehlivosti"),
                  width = 0.14, linewidth = 1.6) +
    geom_point(color = "darkred", size = 3) +
    scale_color_manual(values = c(
      "95% Predikční interval" = "steelblue",
      "95% Interval spolehlivosti" = "firebrick"
    )) +
    scale_y_continuous(labels = function(x) paste0(format(round(x), big.mark = " ", trim = TRUE), " $")) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "bottom",
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(face = "bold")
    ) +
    labs(
      title = title_text,
      subtitle = "1karátový diamant (ostatní parametry: Ideal, G, VS2)",
      x = x_label,
      y = "Predikovaná cena (USD)",
      color = NULL
    )
}

# 1. Brus (Cut)
plot_cat_single("cut", "Predikce ceny podle kvality brusu (Cut)", "Kvalita brusu")

# 2. Barva (Color)
plot_cat_single("color", "Predikce ceny podle stupně zabarvení (Color)", "Stupeň zabarvení")

# 3. Čistota (Clarity)
plot_cat_single("clarity", "Predikce ceny podle stupně čistoty (Clarity)", "Stupeň čistoty")
#
#
#
#
#
#
#
novy_diamant <- tibble(
  carat = 1.0,
  cut = factor("Ideal", levels = levels(df_clean$cut)),
  color = factor("G", levels = levels(df_clean$color)),
  clarity = factor("VS2", levels = levels(df_clean$clarity))
)

p_ci <- exp(predict(m3_log_4c, newdata = novy_diamant, interval = "confidence"))
p_pi <- exp(predict(m3_log_4c, newdata = novy_diamant, interval = "prediction"))

cat("Odhadovaná cena (USD):", round(p_ci[1], 0), "\n")
cat("95% interval spolehlivosti pro průměrnou cenu:", round(p_ci[2], 0), "až", round(p_ci[3], 0), "USD\n")
cat("95% predikční interval pro konkrétní diamant:", round(p_pi[2], 0), "až", round(p_pi[3], 0), "USD\n")
#
#
#
#
#
#
#
#
#
#
#
#
#
cat("--- VIF pro Model 1 (s x, y, z) ---\n")
vif(m1_lin)

cat("\n--- VIF pro Model 3 (vybraný model 4C) ---\n")
vif(m3_log_4c)
#
#
#
#
#
#
#
#| fig-height: 8
#| fig-width: 10
par(mfrow = c(2, 2))
plot(m3_log_4c, pch = 20, col = rgb(0, 0, 0, 0.1))
#
#
#
# Test homoskedasticity (Breusch-Pagan / Cook-Weisberg z balíčku car)
ncvTest(m3_log_4c)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
