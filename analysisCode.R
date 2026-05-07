
# Vorbereitungen
library(mlVAR)
library(tidyverse)
library(openxlsx)
library(car)
library(psych)


daten_unsortiert <- read.xlsx("data.xlsx",  sheet = 1)

#Datensatz verändern
daten <- daten_unsortiert %>%
  group_by(id, day, beep) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE), .groups = "drop")

daten <- daten %>%
  select(-minutes, -valid, -weekday)

daten <- daten %>%
  select(-STARTED, -AB01_01:AB01_07)

daten <- daten %>%
  select(
    -AB01_01,
    -AB01_02,
    -AB01_03,
    -AB01_04,
    -AB01_05,
    -AB01_06,
    -AB01_07
  )
daten <- daten %>%
  select(-AS01, -AS02)
daten <- daten %>%
  select(-alone)
daten <- daten %>%
  select(-location)

daten <- daten %>%
  select(
    -AB02_01, -AB02_02, -AB02_03,      
    -AB03_01, -AB03_02,                
    -AB04_01, -AB04_02,                
    -AB05_01, -AB05_02, -AB05_03, -AB05_04,  
    -AB06_01, -AB06_02, -AB06_03, -AB06_04, -AB06_05, -AB06_06 
  )

#Variablen zusammenfügen
#Mittelwert:
daten$invers_wishtolive <- recode(daten$wishtolive, "1=7; 2=6; 3=5; 4=4; 5=3; 6=2; 7=1")
daten$suicidal_ideation <- (daten$invers_wishtolive + daten$wishtodie + daten$wishtokill) / 3
alpha_suicidal <- daten[, c("invers_wishtolive", "wishtodie", "wishtokill")]
alpha_result <- psych::alpha(alpha_suicidal)
print(alpha_result) #Gesamtalpha bei 0.89!
fa(daten[, c("invers_wishtolive", "wishtodie", "wishtokill")], nfactors = 1)

#Berechnung
#Interaktion von Scham und Schuld
daten$guilty_z <- scale(daten$guilty)[,1]  
daten$ashamed_z <- scale(daten$ashamed)[,1]
daten$interaction <- daten$guilty_z * daten$ashamed_z

#gefilterte Daten:
messungen_pro_subjekt <- table(daten$id)
daten_filtered <- subset(daten, id %in% names(messungen_pro_subjekt[messungen_pro_subjekt >= 20]))
length(unique(daten_filtered$id))

#Prädiktion einzeln
poa_praed <- mlVAR(data = daten_filtered, 
                   vars = c("suicidal_ideation", "poa"),
                   idvar = "id",
                   lags = 1, 
                   dayvar = "day", 
                   beepvar = "beep",
                   verbose = F)
summary(poa_praed)

nea_praed <- mlVAR(data = daten_filtered, 
                   vars = c("suicidal_ideation", "nea"),
                   idvar = "id",
                   lags = 1, 
                   dayvar = "day", 
                   beepvar = "beep",
                   verbose = F)
summary(nea_praed)

guilty_praed <- mlVAR(data = daten_filtered, 
                      vars = c("suicidal_ideation", "guilty"),
                      idvar = "id",
                      lags = 1, 
                      dayvar = "day", 
                      beepvar = "beep",
                      verbose = F)
summary(guilty_praed)

ashamed_praed <- mlVAR(data = daten_filtered, 
                       vars = c("suicidal_ideation", "ashamed"),
                       idvar = "id",
                       lags = 1, 
                       dayvar = "day", 
                       beepvar = "beep",
                       verbose = F)
summary(ashamed_praed)

angry_praed <- mlVAR(data = daten_filtered, 
                     vars = c("suicidal_ideation", "angry"),
                     idvar = "id",
                     lags = 1, 
                     dayvar = "day", 
                     beepvar = "beep",
                     verbose = F)
summary(angry_praed)

afraid_praed <- mlVAR(data = daten_filtered, 
                      vars = c("suicidal_ideation", "afraid"),
                      idvar = "id",
                      lags = 1, 
                      dayvar = "day", 
                      beepvar = "beep",
                      verbose = F)
summary(afraid_praed)

jittery_praed <- mlVAR(data = daten_filtered, 
                       vars = c("suicidal_ideation", "jittery"),
                       idvar = "id",
                       lags = 1, 
                       dayvar = "day", 
                       beepvar = "beep",
                       verbose = F)
summary(jittery_praed)

irritable_praed <- mlVAR(data = daten_filtered, 
                         vars = c("suicidal_ideation", "irritable"),
                         idvar = "id",
                         lags = 1, 
                         dayvar = "day", 
                         beepvar = "beep",
                         verbose = F)
summary(irritable_praed)

interaction_praed <- mlVAR(data = daten_filtered, 
                           vars = c("suicidal_ideation", "interaction"),
                           idvar = "id",
                           lags = 1, 
                           dayvar = "day", 
                           beepvar = "beep",
                           verbose = F)
summary(interaction_praed)

#ohne Interaktion
gefilterte_Ergebnisse <- mlVAR(data = daten_filtered,
                               vars = c("suicidal_ideation", "poa", "nea", "guilty", "ashamed", "angry", "irritable", "afraid", "jittery"),
                               idvar = "id",
                               lags = 1,
                               dayvar = "day",
                               beepvar = "beep",
                               verbose = FALSE)
summary(gefilterte_Ergebnisse)

#mit Interaktion
gefilterte_Ergebnisse_Interaktion <- mlVAR(data = daten_filtered,
                                           vars = c("suicidal_ideation", "poa", "nea", "guilty", "ashamed", "angry", "irritable", "afraid", "jittery", "interaction"),
                                           idvar = "id",
                                           lags = 1,
                                           dayvar = "day",
                                           beepvar = "beep",
                                           verbose = FALSE)
summary(gefilterte_Ergebnisse_Interaktion)

#Überprüfung mit VPs die einen Mindestdurchschnitt bei Suizidalität haben
summary(daten_filtered$suicidal_ideation)
ids_mit_hoher_Suizidalität <- daten_filtered %>%
  group_by(id) %>%
  summarise(mittelwert_suicidal_ideation = mean(suicidal_ideation, na.rm = TRUE)) %>%
  filter(mittelwert_suicidal_ideation >= 3)

daten_hohe_Suizidalität <- daten_filtered %>%
  filter(id %in% ids_mit_hoher_Suizidalität$id)
variablen <- c("poa", "nea", "guilty", "ashamed", "angry", "irritable", "afraid", "jittery")
between_var <- daten_hohe_Suizidalität %>%
  group_by(id) %>%
  summarise(across(c(poa, nea, guilty, ashamed, angry, irritable, afraid, jittery), mean, na.rm = TRUE)) %>%
  summarise(across(everything(), var))
tabelle <- daten_hohe_Suizidalität %>%
  summarise(across(
    c(suicidal_ideation, poa, nea, guilty, ashamed, angry, irritable, afraid, jittery, interaction),
    list(mean = mean, median = median, sd = sd),
    na.rm = TRUE
  ))

#einzelne Berechnungen 
poa_new <- mlVAR(data = daten_hohe_Suizidalität, 
                 vars = c("suicidal_ideation", "poa"),
                 idvar = "id",
                 lags = 1, 
                 dayvar = "day", 
                 beepvar = "beep",
                 verbose = F)
summary(poa_praed)

nea_new <- mlVAR(data = daten_hohe_Suizidalität, 
                 vars = c("suicidal_ideation", "nea"),
                 idvar = "id",
                 lags = 1, 
                 dayvar = "day", 
                 beepvar = "beep",
                 verbose = F)
summary(nea_praed)

guilty_praed <- mlVAR(data = daten_hohe_Suizidalität, 
                      vars = c("suicidal_ideation", "guilty"),
                      idvar = "id",
                      lags = 1, 
                      dayvar = "day", 
                      beepvar = "beep",
                      verbose = F)
summary(guilty_praed)

ashamed_praed <- mlVAR(data = daten_hohe_Suizidalität, 
                       vars = c("suicidal_ideation", "ashamed"),
                       idvar = "id",
                       lags = 1, 
                       dayvar = "day", 
                       beepvar = "beep",
                       verbose = F)
summary(ashamed_praed)

angry_praed <- mlVAR(data = daten_hohe_Suizidalität, 
                     vars = c("suicidal_ideation", "angry"),
                     idvar = "id",
                     lags = 1, 
                     dayvar = "day", 
                     beepvar = "beep",
                     verbose = F)
summary(angry_praed)

afraid_praed <- mlVAR(data = daten_hohe_Suizidalität, 
                      vars = c("suicidal_ideation", "afraid"),
                      idvar = "id",
                      lags = 1, 
                      dayvar = "day", 
                      beepvar = "beep",
                      verbose = F)
summary(afraid_praed)

jittery_praed <- mlVAR(data = daten_hohe_Suizidalität, 
                       vars = c("suicidal_ideation", "jittery"),
                       idvar = "id",
                       lags = 1, 
                       dayvar = "day", 
                       beepvar = "beep",
                       verbose = F)
summary(jittery_praed)

irritable_praed <- mlVAR(data = daten_hohe_Suizidalität, 
                         vars = c("suicidal_ideation", "irritable"),
                         idvar = "id",
                         lags = 1, 
                         dayvar = "day", 
                         beepvar = "beep",
                         verbose = F)
summary(irritable_praed)

interaction_praed <- mlVAR(data = daten_hohe_Suizidalität, 
                           vars = c("suicidal_ideation", "interaction"),
                           idvar = "id",
                           lags = 1, 
                           dayvar = "day", 
                           beepvar = "beep",
                           verbose = F)
summary(interaction_praed)

#ohne Interaktion
ohneInteraktion_hohe_Suizidalität <- mlVAR(data = daten_hohe_Suizidalität,
                                           vars = c("suicidal_ideation", "poa", "nea", "guilty", "ashamed", "angry", "irritable", "afraid", "jittery"),
                                           idvar = "id",
                                           lags = 1,
                                           dayvar = "day",
                                           beepvar = "beep",
                                           verbose = FALSE)
summary(ohneInteraktion_hohe_Suizidalität)

daten_hohe_Suizidalität %>%
  select("id", all_of(variablen)) %>%          
  group_by(id) %>%                           
  summarise(across(all_of(variablen), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  summarise(across(all_of(variablen), ~ var(.x, na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Between_Var") %>%
  arrange(Between_Var)

#mit Interaktion
mitInteraktion_hohe_Suizidalität <- mlVAR(data = daten_hohe_Suizidalität,
                                          vars = c("suicidal_ideation", "poa", "nea", "guilty", "ashamed", "angry", "irritable", "afraid", "jittery", "interaction"),
                                          idvar = "id",
                                          lags = 1,
                                          dayvar = "day",
                                          beepvar = "beep",
                                          verbose = FALSE)
summary(mitInteraktion_hohe_Suizidalität)

#deskriptive Statistik
daten_filtered %>%
  distinct(id, bcount) %>%    
  summarise(
    mean_bcount = mean(bcount),
    sd_bcount = sd(bcount, na.rm = TRUE)
  )
mean(daten_filtered$suicidal_ideation)
daten_filtered %>%
  group_by(id) %>%
  summarise(mean_suicidal = mean(suicidal_ideation, na.rm = TRUE)) %>%
  summarise(
    mean_inter = round(mean(mean_suicidal, na.rm = TRUE), 3),
    sd_inter = round(sd(mean_suicidal, na.rm = TRUE), 3)
  )
deskrip_Emot <- daten_filtered %>%
  summarise(
    across(
      c(poa, nea, guilty, ashamed, angry, irritable, afraid, jittery),
      list(mean = ~mean(.x, na.rm = TRUE),
           sd = ~sd(.x, na.rm = TRUE),
           median = ~median(.x))
    )
  )
print(deskrip_Emot)
median(daten_filtered$poa)
median(daten_filtered$suicidal_ideation)

#Prüfung der Vorraussetzung
modell <- lmer(
  suicidal_ideation ~ poa + nea + guilty + ashamed + angry + irritable + afraid + jittery + interaction + (1 | id),
  data = daten_filtered
)
# 1. Lineare Beziehung überprüft --> verletzt
check_model(modell)  
plot_model(modell, type = "resid")
raintest(reg.fit) 
# 2. Homoskedastizität  überprüft (verletzt)
reg.fit <- lm(suicidal_ideation ~ poa + nea + guilty + ashamed + angry + irritable + afraid + jittery + interaction, data=daten_filtered) 
library(olsrr)
ols_plot_resid_fit(reg.fit) 
ols_test_breusch_pagan(reg.fit) 
#3. Normalverteilung der Residuen überprüft (Vorraussetzung verletzt)
qqnorm(resid(modell)); qqline(resid(modell), col = "red")
residuen <- residuals(modell)
# Kolmogorov-Smirnov-Test (gegen Normalverteilung) 
ks.test(residuen, "pnorm", mean = mean(residuen), sd = sd(residuen))
shapiro.test(residuen)

install.packages("nortest")
library(nortest)
ad.test(residuen)
# 4. Multikollinearität überprüft --> teilweise verletzt
ols_vif_tol(reg.fit) 
# 5. Ausreißer
ols_plot_resid_lev(reg.fit) 
ols_plot_resid_stud(reg.fit) 
cooksD <- cooks.distance(reg.fit)
plot(cooksD, type = "h", main = "Cook's Distance")
abline(h = 4/length(cooksD), col = "red")  # grobe Schwelle
