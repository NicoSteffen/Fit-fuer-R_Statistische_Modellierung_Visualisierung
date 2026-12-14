# https://stephangoerigk.github.io/CFH_R_bookdown/über-dieses-skript.html
# https://github.com/NicoSteffen/Fit-fuer-R_Statistische_Modellierung_Visualisierung


df = readRDS(url("https://raw.githubusercontent.com/NicoSteffen/Fit-fuer-R_Statistische_Modellierung_Visualisierung/main/klinische_patientendaten.rds"))

head(df)
str(df)
names(df)
summary(df) #fehlende Werte
nrow(df)


# Einfaktorielle ANOVA ----------------------------------------------------

df$change_bdi = df$BDI_T0 - df$BDI_T1

# Voraussetzungen
# varianzhomogenität / Homoskedastizität - Levene test 

library(car)
leveneTest(change_bdi ~ Klinik, data = df, center ="mean")

# NV - Shapiro Wilk
df$change_bdi[df$Klinik == "Berlin"]
shapiro.test(df$change_bdi[df$Klinik == "Berlin"])

by(df$change_bdi, df$Klinik, shapiro.test)

# visuell
qqnorm(df$change_bdi[df$Klinik == "Berlin"])

mod = lm(change_bdi ~ Klinik, data = df)
av = anova(mod)

library(report)
report(av)
report_table(av)


# Post Hoc
library(emmeans)
emmeans(mod, pairwise ~ Klinik)


# Tabelle erstellen Beispiel 
posthoc_av = emmeans(mod, pairwise ~ Klinik)
posthoc_av$emmeans
t1 = as.data.frame(posthoc_av$emmeans)
t1$KI = paste0("[", round(t1$lower.CL,2),", ", round(t1$upper.CL,2), "]")
t1 = t1[,c("Klinik", "emmean", "SE", "df", "KI")]
t1$emmean = round(t1$emmean,2)
t1$SE = round(t1$SE,2)
names(t1) = c("Klinik", "MW", "SE", "df", "95%-KI")
t1

# in flextable umwandeln 
library(flextable)

ft1 = flextable(t1)
ft1 = add_header_lines(ft1, values = "Mittlere Veränderung im BDI nach Klinik")
ft1 = add_header_lines(ft1, values = "Tabelle 1")
ft1 = add_footer_lines(ft1, values = "Anmerkung. MW = Mittelwert, SW = Standardfehler, df = Freiheitsgrade, 95% KI = 95% Konfidenzintervall")
ft1 = theme_apa(ft1)
ft1 = align(ft1, i = c(1,2), align = "left", part = "header")
ft1 = align(ft1, align = "left", part = "footer")
ft1 = autofit(ft1)
ft1

save_as_docx(ft1, path = "Tabelle_1.docx")

# Mehrfaktorielle ANOVA ---------------------------------------------------


# Empfehlung: afex
library(afex)
av2 = aov_ez(data = df, id = "ID", between = c("Klinik", "Gruppe"), dv = "change_bdi")

emmeans(av2, pairwise ~ Klinik)
emmeans(av2, pairwise ~ Gruppe)
emmeans(av2, pairwise ~ Klinik * Gruppe)


# Multiple Regression -----------------------------------------------------

mod2 = lm(BDI_T0 ~ Resilienz * Geschlecht, data = df)
summary(mod2)

# Grand Mean Zentrierung
df$Resilienz_c = df$Resilienz - mean(df$Resilienz)

mod = lm(BDI_T0 ~ Resilienz_c * Geschlecht, data = df)
summary(mod)

trend = emmeans::emtrends(mod, pairwise ~ Geschlecht, var = "Resilienz_c")
test(trend)

# NV der Residuen 
qqnorm(rstandard(mod), cex = 1.5)
qqline(rstandard(mod))
shapiro.test(rstandard(mod))

# Homoskedastizität
plot(mod, 1, cex = 2)

library(lmtest)
bptest(mod) #Breusch-Pagan test

# Multikollinearität
library(olsrr)
ols_vif_tol(mod) # VIF unter 10, im schnitt nicht substatntiell größer als 1
# Tolernace niedriger als 0.2

library(performance)
check_model(mod)

library(report)
report(mod)
report_table(mod)


jpeg(file = "Abbildung_1.jpg", width = 15, 
     height = 10, units = "cm", res = 300)

ggplot(data = df, aes(x = Resilienz_c, y = BDI_T0, colour = Geschlecht, fill = Geschlecht)) +
  geom_point(alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", alpha = 0.2, linewidth = 1) +
  labs(
    title = "Abbildung 1. Zusammenhang zwischen Resilienz und Depressivität nach Geschlecht",
    x = "Resilienz (zentriert)",
    y = "Depressivität (BDI-Wert zu T0)",
    colour = "Geschlecht",
    fill = "Geschlecht"
  ) +
  scale_colour_manual(values = c("#61243F", "#D32D7D")) +
  scale_fill_manual(values = c("#61243F", "#D32D7D")) +
  theme_minimal() 
  
dev.off()


# ANOVA mit Messwiederholung ----------------------------------------------

library(tidyr)

df_wide = df[,c("ID","Gruppe", "Klinik", "BDI_T0","BDI_T1",   "BDI_T2")]

df_long = pivot_longer(data = df_wide, 
                       cols = c("BDI_T0", "BDI_T1", "BDI_T2"), 
                       names_to = "Time", 
                       values_to = "BDI")

df_long$Time = factor(df_long$Time)

mod3 = afex::aov_ez(id = "ID", data = df_long, within = "Time", dv = "BDI")
summary(mod3)

emmeans(mod3, pairwise ~ Time)


ggplot(data = df_long, aes(x = Time, y = BDI )) +
  geom_line(aes(group = ID), color = "green", alpha = .5) +
  stat_summary() 



# Mixed Design  -----------------------------------------------------------


mod4 = aov_ez(dv = "BDI", within = "Time", between = "Gruppe", id = "ID", data = df_long)
summary(mod4)


pos <- position_jitter(width = 0.15, height = 0, seed = 123)

ggplot(data = df_long, aes(x = Time, y = BDI, colour = Gruppe)) +
  # 1. Individuelle Verläufe (Spaghetti-Linien + Punkte) im Hintergrund
  geom_line(aes(group = ID), alpha = 0.25, linewidth = 0.4) +
  geom_point(aes(group = ID), alpha = 0.35, size = 1.5) +
  # 2. Gruppenmittelwerte + Fehlerbalken deutlich im Vordergrund
  stat_summary(size = 0.8, linewidth = 0.9) +
  stat_summary(geom = "line", aes(group = Gruppe), linewidth = 1.2) +
  labs(
    title = "Interaktion Gruppe x Zeit",
    x = "Zeitpunkt",
    y = "Depressivität"
  )











