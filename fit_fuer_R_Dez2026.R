df = readRDS(url("https://raw.githubusercontent.com/NicoSteffen/Fit-fuer-R_Statistische_Modellierung_Visualisierung/main/klinische_patientendaten.rds"))

head(df)
str(df)
names(df)
summary(df)
nrow(df)
View(df)


# Einfaktorielle ANOVA ----------------------------------------------------

df$change_BDI = df$BDI_T0 - df$BDI_T1

# Normalverteilung

df$change_BDI[df$Klinik == "München"]
shapiro.test(df$change_BDI[df$Klinik == "München"])

by(df$change_BDI, df$Klinik, shapiro.test)

qqnorm(df$change_BDI[df$Klinik == "München"])
qqline(df$change_BDI[df$Klinik == "München"])

# Varianzhomogenität
# install.packages("car")
library(car)
leveneTest(change_BDI ~ Klinik, data = df)

mod = lm(change_BDI ~ Klinik, data = df)
av = anova(mod)

library(report)
report(av)
report_table(av)

# Post Hoc Analysen 
library(emmeans)
posthoc = emmeans(mod, pairwise ~ Klinik)
posthoc$emmeans
t1 = as.data.frame(posthoc$emmeans)
t1$KI = paste0("[", round(t1$lower.CL, 2), ", ", round(t1$upper.CL, 2), "]")
t1 = t1[,c("Klinik", "emmean", "SE", "df", "KI")]
t1$emmean = round(t1$emmean, 2)
t1$SE = round(t1$SE, 2)
names(t1) = c("Klinik", "MW", "SE", "df", "95%-KI")
t1

library(flextable)
ft1 = flextable(t1)
ft1 = add_header_lines(ft1, values = "Mittlere Veränderung im BDI nach Klinik")
ft1 = add_header_lines(ft1, values = "Tabelle 1")
ft1 = add_footer_lines(ft1, values = "MW = Mittelwert, SE = Standardfehler, df = Freiheitsgrade, 95% KI = 95% Konfidenzintervall")
ft1 = theme_apa(ft1)
ft1 = align(ft1, i = c(1,2), align = "left", part = "header")
ft1 = align(ft1, align = "left", part = "footer")
ft1 = autofit(ft1)
ft1

# cheat sheet flextable 

save_as_docx(ft1, path = "Table_1.docx")


# Mehrfaktorielle ANOVA ---------------------------------------------------

library(afex)
aov_ez(data = df, id = "ID", between = c("Klinik", "Gruppe"), dv = "change_BDI")

aov = aov_ez(data = df, id = "ID", between = c("Klinik", "Gruppe"), dv = "change_BDI")

emmeans(aov, pairwise ~ Klinik)
emmeans(aov, pairwise ~ Gruppe)
emmeans(aov, pairwise ~ Klinik * Gruppe)

# Korrelation 
cor(df$BDI_T0, df$BDI_T1)
cor.test(df$BDI_T0, df$BDI_T1, alternative = "greater", method = "pearson")


# Multiple Regression -----------------------------------------------------

mod2 = lm(BDI_T0 ~ Resilienz * Geschlecht, data = df)
summary(mod2)

# Grand mean Zentrierung 
df$Resilienz_c = df$Resilienz - mean(df$Resilienz)

mod3 = lm(BDI_T0 ~ Resilienz_c * Geschlecht, data = df)
summary(mod3)

trend = emtrends(mod3, pairwise ~ Geschlecht, var = "Resilienz_c")
test(trend)

# Voraussetzungen 

# NV der Residuen 
qqnorm(rstandard(mod3))
shapiro.test(rstandard(mod3))

# Homoskedastizität
plot(mod3, 1)

library(lmtest)
bptest(mod3)

# Multikollinearität
library(olsrr)
ols_vif_tol(mod3)

library(performance)
check_model(mod3)

report(mod3)
report_table(mod3)

ft2 = flextable(report_table(mod3))

library(ggplot2)

jpeg(file = "Abbildung1.jpg", width = 15, height = 10, units = "cm", res = 300)

ggplot(data = df, aes(x = Resilienz_c, y = BDI_T0, colour = Geschlecht, fill = Geschlecht)) +
  geom_point(alpha = 0.5, size = 1) +
  geom_smooth(method = "lm", alpha = 0.2) +
  scale_color_manual(values = c("#61243F", "#D32D7D")) +
  scale_fill_manual(values = c("#61243F", "#D32D7D")) +
  theme_minimal() +
  labs(title = "Abbildung 1. XY",
       x = "Resilienz - Zentriert",
       y = "Baseline BDI")

dev.off()


# Mixed Design ------------------------------------------------------------

df_wide = df[, c("ID", "Gruppe", "Klinik", "BDI_T0", "BDI_T1", "BDI_T2")]

library(tidyr)

df_long = pivot_longer(data = df_wide,
                       cols = c("BDI_T0", "BDI_T1", "BDI_T2"),
                       names_to = "Time",
                       values_to = "BDI")

mod4 = aov_ez(id = "ID", within = "Time", between = "Gruppe", dv = "BDI", data = df_long)
summary(mod4)





