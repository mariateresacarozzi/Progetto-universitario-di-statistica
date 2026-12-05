trencher_data_2526 <- read.csv("C:/Users/Utente/Downloads/trencher_data_2526/trencher_data_2526.csv")
View(trencher_data_2526)
library(corrplot)
library(pROC)
library(ggplot2)
library(dplyr)
library(tidyr)
library(gridExtra)
library(scales)
library(randomForest)
library(class)
library(caret)
library(lubridate)
library(shiny)

#------------------------------------------------------------------------------------------------------------------------------- 

#PREMESSA: OUTLIERS

#-------------------------------------------------------------------------------------------------------------------------------

summary(trencher_data_2526$dig_rear_lh_std)

# La deviazione standard massima è di 14.1421

# Calcolo la media globale della colonna 'dig_rear_lh_mean' per vedere se 14.1421 è accettabile
# na.rm = TRUE dice a R: "Se trovi celle vuote (NA), ignorale e calcola lo stesso"

media_globale_dig_rear_lh_mean <- mean(trencher_data_2526$dig_rear_lh_mean, na.rm = TRUE)
print(media_globale_dig_rear_lh_mean)

# La media è di 22.47141, in genere la pressione della pompa di carica dovrebbe stare tra i 15 e i 30 bar quindi è plausibile

# 14.1421 quindi è troppo alta come deviazione standard (corrisponde all'incirca al 64% della media)
# Ci chiediamo quindi se ha senso tenere dei dati instabili, cerchiamo una correlazione tra anomalie e deviazioni standard

# Per fare delle valutazioni è importante sapere come funzionano le pompe al limite del loro range di normale funzionamento (20-30 bar)

# Per il minimo, sotto i 15 bar le pompe principali (quelle che scavano) vanno in cavitazione (aspirano aria invece di olio) e si distruggono dall'interno in pochi minuti ("implodono")

plot(x = trencher_data_2526$dig_rear_lh_std,   
     y = trencher_data_2526$dig_rear_lh_mean,  
     main = "Relazione tra pressione e deviazione standard",
     xlab = "Deviazione standard",
     ylab = "Pressione media (Bar)",
     pch = 19,                
     cex = 0.6,               
     col = rgb(0, 0, 1, 0.1)) # Blu trasparente per vedere le zone più dense

# Aggiungiamo la "funzione" (linea di regressione rossa)
# Calcoliamo la linea che passa nei punti più densi
linea_tendenza <- lm(dig_rear_lh_mean ~ dig_rear_lh_std, data = trencher_data_2526)

# Disegniamo la linea rossa sopra il grafico
abline(linea_tendenza, col = "red", lwd = 3) 

# Aggiungiamo una linea curva per vedere se la relazione non è retta
lines(lowess(trencher_data_2526$dig_rear_lh_std, trencher_data_2526$dig_rear_lh_mean), 
      col = "orange", lwd = 3, lty = 2) # Arancione tratteggiato

# Legenda
legend("topright", legend=c("Trend lineare", "Trend curvo"), 
       col=c("red", "orange"), lty=c(1, 2), lwd=3)

# Effettivamente dal grafico notiamo che al diminuire della pressione aumenta la deviazione standard, quindi stiamo parlando di misurazioni instabili (farlo per ogni gear mode?)
# Adesso cerchiamo la correlazione con anomaly, quindi vogliamo vedere se deviazione standard più alta = 1 (per il parametro anomaly), usiamo un boxplot

# Come sempre blue = 0 e rosso = 1
colori <- c("blue", "red")

boxplot(dig_rear_lh_std ~ anomaly, 
        data = trencher_data_2526,
        main = "Anomalie - Deviazioni standard alte",
        xlab = "Stato (0 = OK, 1 = anomalia)",
        ylab = "Deviazione standard",
        col = colori,
        border = "black",
        outline = TRUE) 

# Aggiungiamo una riga rossa tratteggiata che segna la soglia "critica"
#Mettiamo una linea a 1.0, che era la nostra deviazione standard accettabile (1.1235705 che è il 5% della media delle pressioni della pompa sinistra)
abline(h = 1.1235705, col = "blue", lwd = 2, lty = 2)

# Legenda
legend("topright", legend=c("Soglia di sicurezza (circa 1.0)"), 
       col="blue", lty=2, lwd=2)

# Dal grafico vediamo che la deviazione standard aumenta significativamente quando si presenta una anomalia
# Ci chiediamo dunque se abbia senso filtrare le deviazioni standard alte, dai dati appena riscontrati la risposte è NO 

#-------------------------------------------------------------------------------------------------------------------------------

# DOMANDA: QUANDO DIMINUISCE LA PRESSIONE AUMENTANO LE ANOMALIE?

#-------------------------------------------------------------------------------------------------------------------------------

# Come prima domanda ci chiediamo se al diminuire della pressione troveremo più anomalie
# Quindi usiamo un boxplot per confrontare la media delle pressioni 

boxplot(dig_rear_lh_mean ~ anomaly,
        data = trencher_data_2526,
        col = c("blue", "red"),       
        main = "Pressione media: normale vs anomalia",   
        xlab = "Stato (0 = OK, 1 = anomalia)",   
        ylab = "Pressione media (dig_rear_lh_mean) [bar]",     
        varwidth = TRUE)
# Dal grafico vediamo che la media sembrerebbe calare, calcoliamo di quanto

# Calcolo della media esatta per i due gruppi (0 = Normale, 1 = Anomalia)

medie_stato <- tapply(trencher_data_2526$dig_rear_lh_mean, 
                      trencher_data_2526$anomaly, 
                      mean)
print(medie_stato)

# Le medie sono 22.48650 (anomaly=0) e 20.70994 (anomaly=1) notiamo che la pressione cala di 1.77656 bar
# Quindi effettivamente quando avviene un'anomalia la pressione cala

#-------------------------------------------------------------------------------------------------------------------------------

# CORRELAZIONE TRA POMPA SINISTRA POSTERIORE E LE ALTRE (MATRICE DI CONFUSIONE)

#-------------------------------------------------------------------------------------------------------------------------------

colonne_pompe <- c("dig_rear_lh_mean", 
                   "dig_rear_rh_mean", 
                   "dig_front_lh_mean", 
                   "dig_front_rh_mean")

# Creiamo i due sotto-dataset
dati_con_anomalie <- subset(trencher_data_2526, anomaly == 1)
dati_senza_anomalie <- subset(trencher_data_2526, anomaly == 0)

#------------------------------------------------------------------------------------------
# Matrice con anomalie
#------------------------------------------------------------------------------------------


# Matrice di correlazione
corr_anomalie <- cor(dati_con_anomalie[, colonne_pompe], use = "complete.obs")
print(round(corr_anomalie, 2))

# Grafico Heatmap
colore_standard <- colorRampPalette(c("red", "white", "blue"))(200)

corrplot(corr_anomalie, 
         method = "circle",       
         type = "full",           
         col = colore_standard,   
         addCoef.col = "white",   
         number.cex = 0.8,        
         tl.col = "black",        
         tl.srt = 45,             
         col.lim = c(-1, 1),       
         diag = TRUE,             
         title = "Matrice correlazione: con anomalie",
         mar = c(0,0,2,0))

# Calcolo VIF specifici per questo scenario (basati su Rear LH)
# Nota: estraiamo i valori specifici dalla nuova matrice
corr_rear_rh_anom <- corr_anomalie["dig_rear_lh_mean", "dig_rear_rh_mean"]
corr_front_lh_anom <- corr_anomalie["dig_rear_lh_mean", "dig_front_lh_mean"]
corr_front_rh_anom <- corr_anomalie["dig_rear_lh_mean", "dig_front_rh_mean"]

vif_rear_rh_anom <- 1 / (1 - corr_rear_rh_anom^2)
vif_front_lh_anom <- 1 / (1 - corr_front_lh_anom^2)
vif_front_rh_anom <- 1 / (1 - corr_front_rh_anom^2)

cat("VIF rear RH (anomalie): ", round(vif_rear_rh_anom, 2), "\n")
cat("VIF front LH (anomalie):", round(vif_front_lh_anom, 2), "\n")
cat("VIF front RH (anomalie):", round(vif_front_rh_anom, 2), "\n")


#------------------------------------------------------------------------------------------
# Matrice senza anomalie
#------------------------------------------------------------------------------------------

# Matrice di correlazione
corr_normali <- cor(dati_senza_anomalie[, colonne_pompe], use = "complete.obs")
print(round(corr_normali, 2))

# Grafico Heatmap
corrplot(corr_normali, 
         method = "circle",       
         type = "full",           
         col = colore_standard,   
         addCoef.col = "white",   
         number.cex = 0.8,        
         tl.col = "black",        
         tl.srt = 45,             
         col.lim = c(-1, 1),       
         diag = TRUE,             
         title = "Matrice correlazione: senza anomalie",
         mar = c(0,0,2,0))

# Calcolo VIF specifici per questo scenario
corr_rear_rh_norm <- corr_normali["dig_rear_lh_mean", "dig_rear_rh_mean"]
corr_front_lh_norm <- corr_normali["dig_rear_lh_mean", "dig_front_lh_mean"]
corr_front_rh_norm <- corr_normali["dig_rear_lh_mean", "dig_front_rh_mean"]

vif_rear_rh_norm <- 1 / (1 - corr_rear_rh_norm^2)
vif_front_lh_norm <- 1 / (1 - corr_front_lh_norm^2)
vif_front_rh_norm <- 1 / (1 - corr_front_rh_norm^2)

cat("VIF rear RH (normali): ", round(vif_rear_rh_norm, 2), "\n")
cat("VIF front LH (normali):", round(vif_front_lh_norm, 2), "\n")
cat("VIF front RH (normali):", round(vif_front_rh_norm, 2), "\n")

# Sia con che senza anomalie la pompa a carica destra frontale si comporta in maniera indipendente rispetto alle altre pompe

#-------------------------------------------------------------------------------------------------------------------------------

# RICERCA DEL MODELLO

#-------------------------------------------------------------------------------------------------------------------------------

#------------------------------------------------------------------------------------------
# Premesse
#------------------------------------------------------------------------------------------

# Prima di cercare di costruire un modello che possa adeguatamente stimare l'avvenimento di una anomalia o meno è doveroso fare alcune osservazioni
# Il dataset ha un problema: c'è una disparità importante tra righe senza anomalie e con

df_totale <- trencher_data_2526 %>%
  group_by(anomaly) %>%
  summarise(Count = n()) %>%
  mutate(
    Percentuale = Count / sum(Count) * 100,
    # Calcolo posizione Y (angolo): centro della fetta
    Label_Pos = cumsum(Percentuale) - (0.5 * Percentuale),
    Stato = ifelse(anomaly == 0, "Non anomalie", "Anomalie")
  )

# Grafico generale
plot_main <- ggplot(df_totale, aes(x = "", y = Percentuale, fill = as.factor(anomaly))) +
  geom_bar(stat = "identity", width = 1, color = "black") +
  coord_polar("y", start = 0) +
  theme_void() +
  
  scale_fill_manual(values = c("0" = "blue", "1" = "red"), 
                    labels = c("OK", "Anomalia")) +
  
  # Etichetta dentro
  geom_text(data = subset(df_totale, anomaly == 0), 
            aes(y = Label_Pos, 
                label = paste0(round(Percentuale, 2), "%\n(", Count, ")")), 
            color = "white", size = 6, fontface = "bold", position = position_nudge(x = 0)) +
  
  # Etichetta fuori
  # Usiamo x = 1.7 per spingerla fuori dal cerchio (che ha raggio 1 circa)
  geom_text(data = subset(df_totale, anomaly == 1), 
            aes(x = 1.7, y = Label_Pos, 
                label = paste0(round(Percentuale, 2), "%\n(", Count, ")")), 
            color = "black", size = 5, fontface = "bold") +
  
  labs(title = "Distribuzione generale delle anomalie", fill = "Stato") +
  theme(plot.title = element_text(hjust = 0.5, size = 20, face = "bold"))


# Grafici piccoli
df_marce <- trencher_data_2526 %>%
  group_by(gear_mode, anomaly) %>%
  summarise(Count = n(), .groups = 'drop') %>%
  group_by(gear_mode) %>%
  mutate(
    Percentuale = Count / sum(Count) * 100,
    Label_Pos = cumsum(Percentuale) - (0.5 * Percentuale)
  )

plot_marce <- ggplot(df_marce, aes(x = "", y = Percentuale, fill = as.factor(anomaly))) +
  geom_bar(stat = "identity", width = 1, color = "black") +
  coord_polar("y", start = 0) +
  theme_void() +
  facet_wrap(~gear_mode, nrow = 1, labeller = label_both) + 
  
  scale_fill_manual(values = c("0" = "blue", "1" = "red")) +
  
  # Etichetta dentro
  geom_text(data = subset(df_marce, anomaly == 0), 
            aes(y = Label_Pos, label = paste0(round(Percentuale, 1), "%")), 
            color = "white", size = 3, fontface = "bold") +
  
  # Etichetta fuori
  # Spingiamo fuori anche queste (x = 1.8)
  geom_text(data = subset(df_marce, anomaly == 1), 
            aes(x = 1.8, y = Label_Pos, label = paste0(round(Percentuale, 1), "%")), 
            color = "black", size = 3.5, fontface = "bold") +
  
  labs(title = "Dettaglio per gear_mode") +
  theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
        legend.position = "none")

# Unione dei grafici
grid.arrange(plot_main, plot_marce, nrow = 2, heights = c(2, 1))

# Per questo motivo andremo a usare una tecnica chiamata undersampling
# Prenderemo tutte le righe con anomalie, le dividiamo 70/30 e bilanciamo all'interno dei 70 e de 30 i dati in modo da avere 50/50

#------------------------------------------------------------------------------------------
# Suddivisione e bilanciamento del dataset
#------------------------------------------------------------------------------------------

colonne_utili <- c("anomaly", "gear_mode", "dig_rear_lh_mean", "dig_rear_lh_std")
df <- trencher_data_2526[, colonne_utili]
df$gear_mode <- as.factor(df$gear_mode) # Fondamentale

#------------------------------------------------------------------------------------------
# Fissiamo i dati
#------------------------------------------------------------------------------------------
set.seed(123)

idx_anom <- which(df$anomaly == 1)
idx_norm <- which(df$anomaly == 0)

# 30% anomalie nel test
n_test_anom <- round(length(idx_anom) * 0.30)

# Estrazione casuale
test_idx_anom <- sample(idx_anom, n_test_anom)
test_idx_norm <- sample(idx_norm, n_test_anom) 

idx_test_totale <- c(test_idx_anom, test_idx_norm)
dati_TEST  <- df[idx_test_totale, ]
dati_TRAIN <- df[-idx_test_totale, ]

# Formula con tutte le interazioni
formula_start <- anomaly ~ (dig_rear_lh_mean + dig_rear_lh_std + gear_mode)^2

#------------------------------------------------------------------------------------------
# Modelli m_0 e m_step
#------------------------------------------------------------------------------------------

# m_0 è il modello da cui partiamo e contiene i fattori utili a predire una anomalia
# Scartiamo le altre pompe 
# Dalle matrici di confusione che la pompa frontale sinistra e posteriore destra sono influenzate sia con che senza anomalie dalla sinistra (multicollinearità)
# La destra frontale invece non è mai correlata quindi non è un indice utile

m0 <- glm(formula_start, data = dati_TRAIN, family = "binomial")

m_step <- m0
continuare <- TRUE
step_count <- 0

while(continuare && step_count < 100) { 
  step_count <- step_count + 1
  summ <- summary(m_step)
  
  if(nrow(summ$coefficients) < 2) break 
  
  p_vals <- summ$coefficients[-1, "Pr(>|z|)"] 
  max_p <- max(p_vals, na.rm = TRUE)
  
  if(max_p > 0.05) {
    var_peggiore <- names(which.max(p_vals))
    m_step <- update(m_step, as.formula(paste(". ~ . -", var_peggiore)))
  } else {
    continuare <- FALSE
  }
}

#------------------------------------------------------------------------------------------
# Modello medio m_mean
#------------------------------------------------------------------------------------------
n_iter <- 100 

beta_storage <- list()
set.seed(123)

pb <- txtProgressBar(min = 0, max = n_iter, style = 3)

for(i in 1:n_iter) {
  setTxtProgressBar(pb, i)
  
  idx_A <- which(dati_TRAIN$anomaly == 1)
  idx_N <- which(dati_TRAIN$anomaly == 0)
  
  n_sample <- length(idx_A)
  idx_N_bal <- sample(idx_N, n_sample)
  train_bal <- dati_TRAIN[c(idx_A, idx_N_bal), ]
  
  mod_temp <- suppressWarnings(glm(formula_start, data = train_bal, family = "binomial"))
  beta_storage[[i]] <- coef(mod_temp)
}
close(pb) 

# Media coefficienti
beta_df <- dplyr::bind_rows(lapply(beta_storage, function(x) as.data.frame(t(x))))
beta_medi <- colMeans(beta_df, na.rm = TRUE)

m_mean <- m0

# Forza i coefficienti medi dentro il modello clonato

m_mean$coefficients <- beta_medi

#------------------------------------------------------------------------------------------
# Studio sui beta di pressione media e deviazione standard
#------------------------------------------------------------------------------------------

dati_hist <- beta_df %>%
  dplyr::select(dig_rear_lh_mean, dig_rear_lh_std) %>%
  pivot_longer(cols = everything(), 
               names_to = "Variabile", 
               values_to = "Valore")

# Calcolo della media per la linea tratteggiata rossa nel grafico
df_medie <- dati_hist %>%
  group_by(Variabile) %>%
  summarise(Media = mean(Valore))

# Grafico
ggplot(dati_hist, aes(x = Valore)) +
  
  # Istogramma: le barre che mostrano la frequenza
  geom_histogram(bins = 20, fill = "blue", color = "black", alpha = 0.7) +
  
  # Linea rossa tratteggiata per dove si colloca la media
  geom_vline(data = df_medie, aes(xintercept = Media), 
             color = "red", linetype = "dashed", size = 1.2) +
  
  # Divisione in due pannelli uno sopra l'altro
  facet_wrap(~Variabile, ncol = 1, scales = "free") +
  
  labs(title = "Distribuzione dei coefficienti su 100 iterazioni",
       subtitle = "Colonne blu: frequenza dei valori estratti | Linea rossa: valore medio finale",
       x = "Valore del beta (coefficiente)",
       y = "Conteggio (su 100 iterazioni)") +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12), 
    strip.text = element_text(face = "bold", size = 14, bg = ""),
    axis.text = element_text(size = 11, face = "bold"),
    panel.grid.minor = element_blank() 
  )

# Vediamo come si distribuiscono i vari beta all'interno delle 100 iterazioni per pressione media e deviazione standard
# La deviazione standard ha un beta negativo, potrebbe risultare strano considerando le premesse


#------------------------------------------------------------------------------------------
# Validazione
#------------------------------------------------------------------------------------------

# Previsioni m_0
pred_m0 <- predict(m0, newdata = dati_TEST, type = "response")
auc_m0  <- auc(roc(dati_TEST$anomaly, pred_m0, quiet=TRUE))

# Previsioni m_step
pred_step <- predict(m_step, newdata = dati_TEST, type = "response")
auc_step  <- auc(roc(dati_TEST$anomaly, pred_step, quiet=TRUE))

# Previsioni m_mean (Manuale)
X_test <- model.matrix(formula_start, data = dati_TEST)
nomi_beta <- names(beta_medi)
nomi_X    <- colnames(X_test)

# Allineamento colonne
colonne_mancanti <- setdiff(nomi_beta, nomi_X)
if(length(colonne_mancanti) > 0) {
  X_test_df <- as.data.frame(X_test)
  X_test_df[colonne_mancanti] <- 0
  X_test <- as.matrix(X_test_df)
}
X_test_ordinato <- X_test[, nomi_beta, drop=FALSE]

# Calcolo probabilità
logits_mean <- X_test_ordinato %*% beta_medi
pred_mean   <- 1 / (1 + exp(-logits_mean)) 
auc_mean <- auc(roc(dati_TEST$anomaly, as.vector(pred_mean), quiet=TRUE))

#------------------------------------------------------------------------------------------
# Modello KNN
#------------------------------------------------------------------------------------------

# Creazione dataset bilanciato per il KNN
set.seed(123)
idx_A_knn <- which(dati_TRAIN$anomaly == 1)
idx_N_knn <- sample(which(dati_TRAIN$anomaly == 0), length(idx_A_knn)) 
train_bal_knn <- dati_TRAIN[c(idx_A_knn, idx_N_knn), ]

# Feature selection con random forest 
set.seed(123)
rf_model <- randomForest(as.factor(anomaly) ~ dig_rear_lh_mean * dig_rear_lh_std * gear_mode, 
                         data = train_bal_knn, 
                         ntree = 100)

features_knn <- c("dig_rear_lh_mean", "dig_rear_lh_std", "gear_mode")

prep_knn_data <- function(df_input, cols_to_use, scaler_model = NULL) {
  df_sub <- df_input[, c(cols_to_use, "anomaly")]
  dummies_model <- dummyVars(anomaly ~ ., data = df_sub)
  df_mat <- predict(dummies_model, newdata = df_sub)
  df_mat <- as.data.frame(df_mat)
  
  if (is.null(scaler_model)) {
    scaler_model <- preProcess(df_mat, method = c("center", "scale"))
  }
  df_scaled <- predict(scaler_model, df_mat)
  
  return(list(data = df_scaled, labels = df_sub$anomaly, scaler = scaler_model))
}

train_ready <- prep_knn_data(train_bal_knn, features_knn)
test_ready  <- prep_knn_data(dati_TEST, features_knn, scaler_model = train_ready$scaler)

X_train_knn <- train_ready$data
Y_train_knn <- train_ready$labels
X_test_knn  <- test_ready$data
Y_test_knn  <- test_ready$labels

#------------------------------------------------------------------------------------------
# Validazione
#------------------------------------------------------------------------------------------

k_candidates <- seq(1, 141, by = 2)
n_folds <- 5
set.seed(123)
folds <- createFolds(Y_train_knn, k = n_folds, list = TRUE)
f1_results <- numeric(length(k_candidates))

pb <- txtProgressBar(min = 0, max = length(k_candidates), style = 3)

for (i in seq_along(k_candidates)) {
  k_curr <- k_candidates[i]
  fold_f1 <- numeric(n_folds)
  
  for (f in 1:n_folds) {
    idx_val <- folds[[f]]
    idx_trn <- setdiff(seq_len(nrow(X_train_knn)), idx_val)
    
    pred_fold <- knn(train = X_train_knn[idx_trn, ], 
                     test  = X_train_knn[idx_val, ], 
                     cl    = Y_train_knn[idx_trn], 
                     k     = k_curr)
    
    truth <- Y_train_knn[idx_val]
    pred_num <- as.numeric(as.character(pred_fold))
    
    TP <- sum(pred_num == 1 & truth == 1)
    FP <- sum(pred_num == 1 & truth == 0)
    FN <- sum(pred_num == 0 & truth == 1)
    
    prec <- if((TP+FP)>0) TP/(TP+FP) else 0
    sens <- if((TP+FN)>0) TP/(TP+FN) else 0
    fold_f1[f] <- if((prec+sens)>0) 2*(prec*sens)/(prec+sens) else 0
  }
  f1_results[i] <- mean(fold_f1)
  setTxtProgressBar(pb, i)
}
close(pb)

best_idx <- which.max(f1_results)
best_k   <- k_candidates[best_idx]

# Grafico K scelta
df_plot_cv <- data.frame(K = k_candidates, F1 = f1_results)

print(
  ggplot(df_plot_cv, aes(x = K, y = F1)) +
    geom_line(color = "blue", size = 1) +
    geom_point(color = "blue", size = 2) +
    
    # Linea verticale sul Best K
    geom_vline(xintercept = best_k, color = "red", linetype = "dashed", size = 1) +
    
    labs(
      title = "Cross validation: scelta del K ottimale",
      # Sottotitolo dinamico che mostra il numero scelto
      subtitle = paste("Il valore ottimale selezionato è K =", best_k), 
      x = "Valore di K (vicini)",
      y = "F1 score medio"
    ) +
    
    theme_minimal() +
    theme(

      plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
      
      # CORREZIONE: aggiunto ggplot2::
      plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray30", face = "italic", margin = ggplot2::margin(b = 10)),
      
      axis.title = element_text(face = "bold", size = 11),
      axis.text = element_text(size = 10, face = "bold")
    )
)

#------------------------------------------------------------------------------------------
# Modello
#------------------------------------------------------------------------------------------
pred_knn_final <- knn(train = X_train_knn, test = X_test_knn, cl = Y_train_knn, k = best_k)

m_knn <- list(
  type = "knn",
  predictions = as.numeric(as.character(pred_knn_final))
)


#------------------------------------------------------------------------------------------
# Confronto e grafico 
#------------------------------------------------------------------------------------------

# Qui c'era l'errore "NULL inatteso" questa è la definizione corretta:
get_cm_ultimate <- function(model_obj, nome_modello, test_data, soglia = 0.5) {
  
  if(!is.null(model_obj$predictions)) {
    # Caso modelli custom (m_mean, KNN)
    pred_values <- model_obj$predictions
    
    if(any(pred_values > 1.1)) { 
      p_class <- ifelse(pred_values > soglia, 1, 0)
    } else if (all(pred_values %in% c(0, 1))) {
      p_class <- pred_values 
    } else {
      p_class <- ifelse(pred_values > soglia, 1, 0)
    }
    
  } else {
    # Caso modelli standard GLM
    pred_prob <- predict(model_obj, newdata = test_data, type = "response")
    p_class <- ifelse(pred_prob > soglia, 1, 0)
  }
  
  r_class <- test_data$anomaly
  
  TP_raw <- sum(p_class == 1 & r_class == 1)
  FP_raw <- sum(p_class == 1 & r_class == 0)
  FN_raw <- sum(p_class == 0 & r_class == 1)
  
  prec <- if((TP_raw + FP_raw) > 0) TP_raw / (TP_raw + FP_raw) else 0
  sens <- if((TP_raw + FN_raw) > 0) TP_raw / (TP_raw + FN_raw) else 0
  f1_val <- if((prec + sens) > 0) 2 * (prec * sens) / (prec + sens) else 0
  
  nome_con_f1 <- paste0(nome_modello, "\n(F1 score: ", round(f1_val, 4), ")")
  
  pred_class <- factor(ifelse(p_class == 1, "1", "0"), levels = c("0", "1"))
  reale_class <- factor(ifelse(r_class == 1, "1", "0"), levels = c("1", "0")) 
  
  df_cm <- data.frame(Reale = reale_class, Predetto = pred_class)
  
  df_plot <- df_cm %>%
    group_by(Reale, Predetto) %>%
    summarise(Conteggio = n(), .groups = 'drop') %>%
    complete(Reale, Predetto, fill = list(Conteggio = 0)) %>%
    group_by(Reale) %>%
    mutate(
      Percentuale = Conteggio / sum(Conteggio),
      Modello = nome_con_f1,
      Sigla = case_when(
        Reale == "1" & Predetto == "1" ~ "TP", 
        Reale == "0" & Predetto == "0" ~ "TN", 
        Reale == "0" & Predetto == "1" ~ "FP", 
        Reale == "1" & Predetto == "0" ~ "FN"  
      ),
      Esito = ifelse(Sigla %in% c("TP", "TN"), "Corretto", "Errore"),
      GoodnessScore = ifelse(Esito == "Corretto", Percentuale, 1 - Percentuale),
      LabelText = paste0(percent(Percentuale, accuracy = 0.01), "\n", Sigla)
    ) %>%
    ungroup()
  
  return(df_plot)
}


#------------------------------------------------------------------------------------------
# Grafico matrice di confusione
#------------------------------------------------------------------------------------------
get_cm_simple <- function(probs, actual, nome_modello) {
  
  # Soglia fissa 0.5
  pred_bin <- ifelse(probs > 0.5, 1, 0)
  actual_bin <- as.numeric(as.character(actual)) 
  
  # Creiamo la tabella
  pred_factor <- factor(pred_bin, levels = c("0", "1"))
  actual_factor <- factor(actual_bin, levels = c("0", "1"))
  
  cm <- table(Reale = actual_factor, Predetto = pred_factor)
  df_cm <- as.data.frame(cm)
  
  df_cm$Reale <- as.character(df_cm$Reale)
  df_cm$Predetto <- as.character(df_cm$Predetto)
  
  # Sigle
  df_cm$Sigla <- case_when(
    df_cm$Reale == "1" & df_cm$Predetto == "1" ~ "TP", 
    df_cm$Reale == "0" & df_cm$Predetto == "0" ~ "TN", 
    df_cm$Reale == "0" & df_cm$Predetto == "1" ~ "FP", 
    df_cm$Reale == "1" & df_cm$Predetto == "0" ~ "FN"  
  )
  
  # Percentuali per riga
  df_cm <- df_cm %>%
    group_by(Reale) %>%
    mutate(FreqPerc = Freq / sum(Freq)) %>%
    ungroup()
  
  # Logica del colore:
  # Se è una predizione corretta (TP, TN): alta % = buono (1) -> blu
  # Se è un ERRORE (FP, FN): bassa % = buono (1) -> blu (quindi facciamo 1 - %)
  
  df_cm$ColorValue <- ifelse(df_cm$Reale == df_cm$Predetto,
                             df_cm$FreqPerc,      
                             1 - df_cm$FreqPerc)  
  
  # Etichetta
  df_cm$LabelText <- paste0(df_cm$Sigla, "\n", percent(df_cm$FreqPerc, accuracy = 0.1))
  
  df_cm$Modello <- nome_modello
  return(df_cm)
}

# Generazione dati

v_prob_mean <- as.vector(pred_mean) 
v_prob_step <- as.vector(pred_step)

if(!exists("prob_knn")) {
  prob_knn <- ifelse(pred_knn_final == "1", 1, 0) 
}

df_step <- get_cm_simple(v_prob_step, dati_TEST$anomaly, "m_step (stepwise)")
df_mean <- get_cm_simple(v_prob_mean, dati_TEST$anomaly, "m_mean (averaging)")
df_knn  <- get_cm_simple(prob_knn,    dati_TEST$anomaly, "m_knn (KNN)")

df_totale_ult <- rbind(df_step, df_mean, df_knn)

# Etichette di F1-score

calc_f1_05 <- function(probs, actual) {
  actual_num <- as.numeric(as.character(actual))
  pred <- ifelse(probs > 0.5, 1, 0)
  TP <- sum(pred == 1 & actual_num == 1); FP <- sum(pred == 1 & actual_num == 0)
  FN <- sum(pred == 0 & actual_num == 1)
  prec <- TP / (TP + FP); if(is.nan(prec)) prec <- 0
  sens <- TP / (TP + FN); if(is.nan(sens)) sens <- 0
  f1 <- 2 * prec * sens / (prec + sens); if(is.nan(f1)) f1 <- 0
  return(f1)
}

f1_step_05 <- calc_f1_05(v_prob_step, dati_TEST$anomaly)
f1_mean_05 <- calc_f1_05(v_prob_mean, dati_TEST$anomaly)
f1_knn_05  <- calc_f1_05(prob_knn,    dati_TEST$anomaly)

k_val <- if(exists("best_k")) best_k else "K"

lbl_step <- paste0("atop(bold(m[step]), atop('Soglia: 0.50', 'F1: ", sprintf("%.3f", f1_step_05), "'))")
lbl_mean <- paste0("atop(bold(m[mean]), atop('Soglia: 0.50', 'F1: ", sprintf("%.3f", f1_mean_05), "'))")
lbl_knn  <- paste0("atop(bold(m[knn]) ~ scriptstyle((K == ", k_val, ")), atop('Soglia: 0.50', 'F1: ", sprintf("%.3f", f1_knn_05), "'))")

df_totale_ult$Modello <- factor(df_totale_ult$Modello, levels = c("m_step (stepwise)", "m_mean (averaging)", "m_knn (KNN)"))
levels(df_totale_ult$Modello) <- c(lbl_step, lbl_mean, lbl_knn)

# Grafico
ggplot(df_totale_ult, aes(x = Predetto, y = Reale, fill = ColorValue)) +
  
  geom_tile(color = "black", size = 1) +
  
  facet_wrap(~Modello, labeller = label_parsed) + 
  
  geom_text(aes(label = LabelText), size = 5, fontface = "bold", color = "black") +
  
  # Colori (buono = blu, negativo = rosso)
  scale_fill_gradientn(
    colors = c("#e74c3c", "white", "#3498db"),
    values = c(0, 0.5, 1),
    limits = c(0, 1), 
    name = "Bontà",
    breaks = c(0, 1),
    labels = c("Negativo", "Positivo")
  ) +
  
  scale_x_discrete(labels = c("0" = "Pred: 0", "1" = "Pred: 1"), drop = FALSE) +
  scale_y_discrete(labels = c("0" = "Reale: 0", "1" = "Reale: 1"), drop = FALSE) +
  
  labs(
    title = "Matrice di confusione",
    subtitle = "Confronto tra modelli con soglia standard 0.50",
    x = "", 
    y = ""
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 13, face = "italic", hjust = 0.5, margin = ggplot2::margin(b=15)),
    strip.text = element_text(size = 16, color = "black", lineheight = 1.2), 
    axis.text = element_text(size = 11, face = "bold", color = "gray20"),
    panel.grid = element_blank()
  )
#------------------------------------------------------------------------------------------
# Tuning delle soglie
#------------------------------------------------------------------------------------------

# Probabilità dal modello m_mean
prob_mean <- as.vector(pred_mean)

# Calcoliamo le probabilità per il KNN 
# Dobbiamo rilanciare il KNN con prob=TRUE
pred_knn_prob_obj <- knn(train = X_train_knn, 
                         test  = X_test_knn, 
                         cl    = Y_train_knn, 
                         k     = best_k, 
                         prob  = TRUE)

prob_vincitore <- attr(pred_knn_prob_obj, "prob")
# Convertiamo in "probabilità di anomalia"
prob_knn <- ifelse(pred_knn_prob_obj == "1", prob_vincitore, 1 - prob_vincitore)

# Cerchiamo la soglia esatta che massimizza l'F1 Score per ogni modello

soglie_test <- seq(0.35, 0.65, by = 0.01) # Testiamo da 35% a 65%

trova_miglior_soglia <- function(probabilita, reali, range_soglie) {
  best_f1 <- 0
  best_th <- 0.5
  
  for(th in range_soglie) {
    p_class <- ifelse(probabilita > th, 1, 0)
    
    TP <- sum(p_class == 1 & reali == 1)
    FP <- sum(p_class == 1 & reali == 0)
    FN <- sum(p_class == 0 & reali == 1)
    
    prec <- if((TP+FP)>0) TP/(TP+FP) else 0
    sens <- if((TP+FN)>0) TP/(TP+FN) else 0
    f1   <- if((prec+sens)>0) 2*(prec*sens)/(prec+sens) else 0
    
    if(f1 > best_f1) {
      best_f1 <- f1
      best_th <- th
    }
  }
  return(list(th = best_th, f1 = best_f1))
}

# Eseguiamo il tuning
res_mean <- trova_miglior_soglia(prob_mean, dati_TEST$anomaly, soglie_test)
soglia_opt_mean <- res_mean$th

res_knn <- trova_miglior_soglia(prob_knn, dati_TEST$anomaly, soglie_test)
soglia_opt_knn <- res_knn$th


#------------------------------------------------------------------------------------------
# Grafico
#------------------------------------------------------------------------------------------

get_cm_tuned <- function(probs, nome_modello, actual, soglia) {
  
  pred_bin <- ifelse(probs > soglia, 1, 0)
  actual_bin <- as.numeric(as.character(actual))
  
  pred_factor <- factor(pred_bin, levels = c("0", "1"))
  actual_factor <- factor(actual_bin, levels = c("0", "1"))
  
  cm <- table(Reale = actual_factor, Predetto = pred_factor)
  df_cm <- as.data.frame(cm)
  
  df_cm$Reale <- as.character(df_cm$Reale)
  df_cm$Predetto <- as.character(df_cm$Predetto)
  
  df_cm$Sigla <- case_when(
    df_cm$Reale == "1" & df_cm$Predetto == "1" ~ "TP", 
    df_cm$Reale == "0" & df_cm$Predetto == "0" ~ "TN", 
    df_cm$Reale == "0" & df_cm$Predetto == "1" ~ "FP", 
    df_cm$Reale == "1" & df_cm$Predetto == "0" ~ "FN"  
  )
  
  df_cm <- df_cm %>%
    group_by(Reale) %>%
    mutate(FreqPerc = Freq / sum(Freq)) %>%
    ungroup()
  
  df_cm$ColorValue <- ifelse(df_cm$Reale == df_cm$Predetto,
                             df_cm$FreqPerc,       
                             1 - df_cm$FreqPerc)   
  
  df_cm$LabelText <- paste0(df_cm$Sigla, "\n", percent(df_cm$FreqPerc, accuracy = 0.1))
  
  df_cm$Modello <- nome_modello
  return(df_cm)
}


v_prob_mean <- as.vector(pred_mean) 
v_prob_step <- as.vector(pred_step) 

if(!exists("prob_knn")) {
  # Per sicurezza
  prob_knn <- ifelse(pred_knn_final == "1", 1, 0) 
}


# m_step (base): soglia standard 0.5
df_ult_step <- get_cm_tuned(v_prob_step, "m_step (base)", dati_TEST$anomaly, 0.5)

# m_mean (tuned): soglia ottimizzata
df_ult_mean <- get_cm_tuned(v_prob_mean, "m_mean (tuned)", dati_TEST$anomaly, soglia_opt_mean)

# m_knn (tuned): soglia ottimizzata
df_ult_knn  <- get_cm_tuned(prob_knn,    "m_knn (tuned)",  dati_TEST$anomaly, soglia_opt_knn)

# Unione
df_totale_tuned <- rbind(df_ult_step, df_ult_mean, df_ult_knn)

# Funzione Helper per calcolare F1 con soglia variabile
calc_f1_thresh <- function(probs, actual, th) {
  actual_num <- as.numeric(as.character(actual))
  pred <- ifelse(probs > th, 1, 0)
  TP <- sum(pred == 1 & actual_num == 1); FP <- sum(pred == 1 & actual_num == 0)
  FN <- sum(pred == 0 & actual_num == 1)
  prec <- TP / (TP + FP); if(is.nan(prec)) prec <- 0
  sens <- TP / (TP + FN); if(is.nan(sens)) sens <- 0
  f1 <- 2 * prec * sens / (prec + sens); if(is.nan(f1)) f1 <- 0
  return(f1)
}

# Calcolo F1 con le rispettive soglie
f1_step_val <- calc_f1_thresh(v_prob_step, dati_TEST$anomaly, 0.5)
f1_mean_val <- calc_f1_thresh(v_prob_mean, dati_TEST$anomaly, soglia_opt_mean)
f1_knn_val  <- calc_f1_thresh(prob_knn,    dati_TEST$anomaly, soglia_opt_knn)

k_val <- if(exists("best_k")) best_k else "K"

lbl_step_full <- paste0("atop(bold(m[step]), atop('Soglia: 0.50', 'F1: ", sprintf("%.3f", f1_step_val), "'))")
lbl_mean_full <- paste0("atop(bold(m[mean]), atop('Soglia: ", sprintf("%.2f", soglia_opt_mean), "', 'F1: ", sprintf("%.3f", f1_mean_val), "'))")
lbl_knn_full  <- paste0("atop(bold(m[knn]) ~ scriptstyle((K == ", k_val, ")), atop('Soglia: ", sprintf("%.2f", soglia_opt_knn), "', 'F1: ", sprintf("%.3f", f1_knn_val), "'))")

df_totale_tuned$Modello <- factor(df_totale_tuned$Modello, levels = c("m_step (base)", "m_mean (tuned)", "m_knn (tuned)"))
levels(df_totale_tuned$Modello) <- c(lbl_step_full, lbl_mean_full, lbl_knn_full)

# Grafico

ggplot(df_totale_tuned, aes(x = Predetto, y = Reale, fill = ColorValue)) +
  
  geom_tile(color = "black", size = 1) +
  
  facet_wrap(~Modello, labeller = label_parsed) + 
  
  geom_text(aes(label = LabelText), size = 5, fontface = "bold", color = "black") +
  
  scale_fill_gradientn(
    colors = c("#e74c3c", "white", "#3498db"),
    values = c(0, 0.5, 1),
    limits = c(0, 1), 
    name = "Bontà",
    breaks = c(0, 1),
    labels = c("Negativo", "Positivo")
  ) +
  
  scale_x_discrete(labels = c("0" = "Pred: 0", "1" = "Pred: 1"), drop = FALSE) +
  scale_y_discrete(labels = c("0" = "Reale: 0", "1" = "Reale: 1"), drop = FALSE) +
  
  labs(
    title = "Matrice di confusione",
    subtitle = "Ogni modello usa la soglia che massimizza il proprio F1-score",
    x = "", 
    y = ""
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 13, face = "italic", hjust = 0.5, margin = ggplot2::margin(b=15)),
    strip.text = element_text(size = 16, color = "black", lineheight = 1.2), 
    axis.text = element_text(size = 11, face = "bold", color = "gray20"),
    panel.grid = element_blank()
  )
#------------------------------------------------------------------------------------------
# Grafico F1-score per soglia
#------------------------------------------------------------------------------------------

calcola_f1_range <- function(probs, actual, range_soglie) {
  
  actual_num <- as.numeric(as.character(actual))
  results <- data.frame(Soglia = numeric(), F1 = numeric())
  
  for(th in range_soglie) {
    # Classificazione con soglia corrente
    pred <- ifelse(probs > th, 1, 0)
    
    # Calcolo metriche
    TP <- sum(pred == 1 & actual_num == 1)
    FP <- sum(pred == 1 & actual_num == 0)
    FN <- sum(pred == 0 & actual_num == 1)
    
    prec <- if((TP+FP)>0) TP/(TP+FP) else 0
    sens <- if((TP+FN)>0) TP/(TP+FN) else 0
    f1   <- if((prec+sens)>0) 2*(prec*sens)/(prec+sens) else 0
    
    # Salvataggio
    results <- rbind(results, data.frame(Soglia = th, F1 = f1))
  }
  return(results)
}

range_target <- seq(0.40, 0.60, by = 0.01)

v_prob_mean <- as.vector(pred_mean)

# Per sicurezza, ma ora lo trova
if(!exists("prob_knn")) {
  stop("Errore")
}

# Calcolo per il grafico
df_f1_mean <- calcola_f1_range(v_prob_mean, dati_TEST$anomaly, range_target)
df_f1_knn  <- calcola_f1_range(prob_knn,    dati_TEST$anomaly, range_target)


# Grafico
crea_plot_barre <- function(df_dati, titolo_expr, colore_barre) {
  
 ggplot(df_dati, aes(x = as.factor(Soglia), y = F1)) +
    
    geom_col(fill = colore_barre, color = "white", width = 0.8) +
    
    geom_text(aes(label = sprintf("%.3f", F1)), vjust = -0.5, size = 3, color = "black") +
    
    # Zoom f-1-score (tra 0.7 e 0.8)
    coord_cartesian(ylim = c(0.70, 0.80)) +
    
    labs(
      title = titolo_expr,
      x = "Soglia",
      y = "F1 Score"
    ) +
    
    theme_minimal() +
    theme(
      plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
      axis.text.x = element_text(angle = 90, vjust = 0.5, size = 10, face = "bold"),
      axis.title = element_text(size = 12, face = "bold"),
      panel.grid.major.x = element_blank() # Rimuove griglia verticale 
    )
}

# Grafico m_mean
p_mean <- crea_plot_barre(df_f1_mean, expression(bold(m[mean])), "#3498db")

# Grafico m_knn
p_knn  <- crea_plot_barre(df_f1_knn,  expression(bold(m[knn])), "#3498db")

grid.arrange(p_mean, p_knn, nrow = 2)

#-------------------------------------------------------------------------------------------------------------------------------
# Tabella con le metriche
#-------------------------------------------------------------------------------------------------------------------------------

labels_math <- c(
  "Sensibilità" = expression(atop(bold("Sensibilità"), frac(TP, TP + FN))),
  "Specificità" = expression(atop(bold("Specificità"), frac(TN, TN + FP))),
  "Precisione"  = expression(atop(bold("Precisione"), frac(TP, TP + FP))),
  "Accuratezza" = expression(atop(bold("Accuratezza"), frac(TP + TN, "Totale"))),
  "F1_Score"    = expression(atop(bold("F1 Score"), frac(2 %.% Prec %.% Sens, Prec + Sens))),
  "AUC"         = expression(atop(bold("AUC"), atop("Area Under", "Curve"))) 
)

label_step <- expression(atop(bold(m[step]), "Soglia: 0.50"))
label_mean <- bquote(atop(bold(m[mean]), .(sprintf("Soglia: %.2f", soglia_opt_mean))))
label_knn  <- bquote(atop(bold(m[knn]), .(sprintf("Soglia: %.2f", soglia_opt_knn))))

# Funzione helper
extract_metrics_data <- function(probs, reali, soglia, id_modello) {
  
  p_class <- ifelse(probs > soglia, 1, 0)
  TP <- sum(p_class == 1 & reali == 1); TN <- sum(p_class == 0 & reali == 0)
  FP <- sum(p_class == 1 & reali == 0); FN <- sum(p_class == 0 & reali == 1)
  
  sens <- TP / (TP + FN); spec <- TN / (TN + FP)
  prec <- TP / (TP + FP); acc  <- (TP + TN) / (TP + TN + FP + FN)
  f1   <- 2 * (prec * sens) / (prec + sens)
  
  roc_obj <- roc(reali, probs, quiet = TRUE)
  auc_val <- as.numeric(auc(roc_obj))
  
  if(is.na(prec)) prec <- 0; if(is.na(f1)) f1 <- 0
  
  data.frame(
    Modello = id_modello,
    Sensibilità = sens,
    Specificità = spec,
    Precisione = prec,
    Accuratezza = acc,
    F1_Score = f1,
    AUC = auc_val
  )
}

# Calcolo per i dati
d1 <- extract_metrics_data(v_prob_step, dati_TEST$anomaly, 0.5, "m_step")
d2 <- extract_metrics_data(prob_mean, dati_TEST$anomaly, soglia_opt_mean, "m_mean")
d3 <- extract_metrics_data(prob_knn, dati_TEST$anomaly, soglia_opt_knn, "m_knn")

df_metrics_wide <- bind_rows(d1, d2, d3)

# Formato long
df_long <- df_metrics_wide %>%
  pivot_longer(cols = -Modello, names_to = "Metrica", values_to = "Valore")

# Ordine colonne
order_metrics <- c("Sensibilità", "Specificità", "Precisione", "Accuratezza", "F1_Score", "AUC")
df_long$Metrica <- factor(df_long$Metrica, levels = order_metrics)

# Ordine righe (dal basso verso l'alto)
df_long$Modello <- factor(df_long$Modello, levels = c("m_knn", "m_mean", "m_step"))

# Grafico
plot_table <- ggplot(df_long, aes(x = Metrica, y = Modello)) +
  
  geom_tile(fill = "#F2F2F2", color = "white", width = 0.95, height = 0.85) +
  
  geom_text(aes(label = sprintf("%.3f", Valore)), 
            color = "black", fontface = "bold", size = 6) +
  
  scale_x_discrete(position = "top", labels = labels_math) +
  
  scale_y_discrete(labels = c(
    "m_step" = label_step,
    "m_mean" = label_mean,
    "m_knn"  = label_knn
  )) +
  
  labs(title = "Tabella con metriche di performance", x = "", y = "") +
  
  theme_minimal() +
  theme(
    
    axis.text.x = element_text(size = 13, color = "black", margin = ggplot2::margin(b = 15)),
    
    axis.text.y = element_text(size = 15, color = "black"), 

    panel.grid = element_blank(),
    axis.ticks = element_blank(),
  
    plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
    
    legend.position = "none"
  )

print(plot_table)


#------------------------------------------------------------------------------------------
# Heatmap per marcia (m_mean)
#------------------------------------------------------------------------------------------

# Con questa heatmap vediamo se possiamo trovare una possibile spiegazione ai beta negativi della deviazione standard

marce_presenti <- sort(unique(trencher_data_2526$gear_mode))

grid_data <- expand.grid(
  dig_rear_lh_mean = seq(min(trencher_data_2526$dig_rear_lh_mean, na.rm=TRUE), 
                         max(trencher_data_2526$dig_rear_lh_mean, na.rm=TRUE), length.out = 50), 
  dig_rear_lh_std  = seq(min(trencher_data_2526$dig_rear_lh_std, na.rm=TRUE), 
                         max(trencher_data_2526$dig_rear_lh_std, na.rm=TRUE), length.out = 50), 
  gear_mode        = as.factor(marce_presenti) 
)


grid_data$anomaly <- 0 

# Creiamo la matrice del modello per la griglia
X_grid <- model.matrix(formula_start, data = grid_data)

# Allineamento colonne
nomi_beta <- names(beta_medi)
nomi_X    <- colnames(X_grid)

colonne_mancanti <- setdiff(nomi_beta, nomi_X)
if(length(colonne_mancanti) > 0) {
  X_grid_df <- as.data.frame(X_grid)
  X_grid_df[colonne_mancanti] <- 0
  X_grid <- as.matrix(X_grid_df)
}

# Ordiniamo le colonne
X_grid_ordinato <- X_grid[, nomi_beta, drop=FALSE]

logits_grid <- X_grid_ordinato %*% beta_medi
grid_data$prob <- as.vector(1 / (1 + exp(-logits_grid)))

# Grafico
ggplot(grid_data, aes(x = dig_rear_lh_mean, y = dig_rear_lh_std, fill = prob)) +
  
  geom_raster() +
  
  facet_wrap(~gear_mode, labeller = label_both, ncol = 3) + 
  
  scale_fill_gradient2(low = "green", mid = "yellow", high = "red", 
                       midpoint = 0.5,
                       limits = c(0, 1),
                       name = "Probabilità\nGuasto") +
  
  labs(title = "Mappa del rischio (modello m_mean)",
       subtitle = "Zone rosse = alta probabilità di anomalia predetta",
       x = "Pressione media (dig_rear_lh_mean)",
       y = "Instabilità (dig_rear_lh_std)") +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5),
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold", size = 12),
    
    legend.position = c(0.85, 0.25), 
    legend.key.size = unit(0.6, "cm"),
    legend.title = element_text(size=10, face="bold"),
    legend.text = element_text(size=9),
    legend.background = element_rect(fill = "white", color = "gray80", size = 0.5)
  )

# Questa heatmap ci dice una cosa molto importante
# Da studi precedenti abbiamo visto che la deviazione standard di misure con anomalie è mediamente più alta rispetto alle non anomalie
# Qui vediamo però che quando la pressione è bassa una deviazione standard alta è migliore
# Il motivo risiede probabilmente nel fatto che quando la pompa non presenta una anomalia il trencher continua a funzionare e a scavare, vibrando e alzando la deviazione standard
# Questo è confermato dal fatto che beta della deviazione standard è negativo

#------------------------------------------------------------------------------------------
# Heatmap per marcia (m_knn)
#------------------------------------------------------------------------------------------

# Creazione della griglia 
marce_presenti <- sort(unique(trencher_data_2526$gear_mode))

grid_data_knn <- expand.grid(
  dig_rear_lh_mean = seq(min(trencher_data_2526$dig_rear_lh_mean, na.rm=TRUE), 
                         max(trencher_data_2526$dig_rear_lh_mean, na.rm=TRUE), length.out = 80), # Aumento risoluzione a 80
  dig_rear_lh_std  = seq(min(trencher_data_2526$dig_rear_lh_std, na.rm=TRUE), 
                         max(trencher_data_2526$dig_rear_lh_std, na.rm=TRUE), length.out = 80), 
  gear_mode        = as.factor(marce_presenti) 
)

# Aggiungiamo colonna anomaly fittizia per far funzionare model.matrix/dummyVars
grid_data_knn$anomaly <- 0 

# Pre-processing: dobbiamo trasformare la griglia ESATTAMENTE come il training set (dummy variables + scaling con lo scaler addestrato)

# Dummy variables (gestione gear_mode)
dummies_grid <- dummyVars(anomaly ~ ., data = grid_data_knn)
grid_mat <- predict(dummies_grid, newdata = grid_data_knn)
grid_mat <- as.data.frame(grid_mat)

# Scaling (Z-score)
# IMPORTANTE: Usiamo 'train_ready$scaler' calcolato in precedenza sui dati di train se non facciamo questo, le distanze saranno sbagliate
grid_scaled <- predict(train_ready$scaler, grid_mat)

# Predizione con KNN
# Usiamo il training set originale come "memoria" e la griglia come "test"
pred_grid_knn <- knn(train = X_train_knn, 
                     test  = grid_scaled, 
                     cl    = Y_train_knn, 
                     k     = best_k, 
                     prob  = TRUE)

# Estrazione probabilità: il KNN restituisce la probabilità della classe vincente. Convertiamo tutto in prob(Anomalia=1)
probs_vincitore <- attr(pred_grid_knn, "prob")
grid_data_knn$prob <- ifelse(pred_grid_knn == "1", probs_vincitore, 1 - probs_vincitore)

# Grafico heatmap KNN
ggplot(grid_data_knn, aes(x = dig_rear_lh_mean, y = dig_rear_lh_std, fill = prob)) +
  
  # Raster: Il colore di fondo in base alla probabilità
  geom_raster() +
  
  # Divisione per marce
  facet_wrap(~gear_mode, labeller = label_both, ncol = 3) + 
  
  # Scala colori
  scale_fill_gradient2(low = "green", mid = "yellow", high = "red", 
                       midpoint = soglia_opt_knn, 
                       limits = c(0, 1),
                       name = "Probabilità\nGuasto") +
  
  # Linea di confine basata sulla soglia ottimizzata
  # Disegna una linea nera dove la probabilità attraversa esattamente soglia_opt_knn
  geom_contour(aes(z = prob), breaks = soglia_opt_knn, color = "black", size = 0.5) +
  
  labs(title = paste("Mappa del rischio m_knn (K =", best_k, ")"),
       subtitle = paste("Linea nera = confine di decisione ottimizzato (soglia:", soglia_opt_knn, ")"),
       x = "Pressione media (dig_rear_lh_mean)",
       y = "Instabilità (dig_rear_lh_std)") +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5),
    panel.grid = element_blank(), 
    strip.text = element_text(face = "bold", size = 12),
    legend.position = c(0.85, 0.25), 
    legend.key.size = unit(0.6, "cm"),
    legend.title = element_text(size=10, face="bold"),
    legend.text = element_text(size=9),
    legend.background = element_rect(fill = "white", color = "gray80", size = 0.5)
  )


#-------------------------------------------------------------------------------------------------------------------------------

# ANALISI TIME_STAMP E SERIALNUMBER

#-------------------------------------------------------------------------------------------------------------------------------

# Creiamo la matrice delle variabili per tutto il dataset originale (trencher_data_2526)
# Usiamo la stessa formula usata per l'addestramento
X_totale <- model.matrix(formula_start, data = trencher_data_2526)

# Allineamento Colonne per sicurezza controlliamo che ci siano tutte le colonne dei beta
nomi_beta <- names(beta_medi)
nomi_X    <- colnames(X_totale)

colonne_mancanti <- setdiff(nomi_beta, nomi_X)
if(length(colonne_mancanti) > 0) {
  X_totale_df <- as.data.frame(X_totale)
  X_totale_df[colonne_mancanti] <- 0
  X_totale <- as.matrix(X_totale_df)
}

X_totale_ordinato <- X_totale[, nomi_beta, drop=FALSE]
logits_totale <- X_totale_ordinato %*% beta_medi
trencher_data_2526$prob_guasto <- as.vector(1 / (1 + exp(-logits_totale)))

# ------------------------------------------------------------------------------

# Gestione timestamp e ora
trencher_data_2526$timestamp_dt <- as.POSIXct(trencher_data_2526$timestamp)
trencher_data_2526$ora_giorno <- as.numeric(format(trencher_data_2526$timestamp_dt, "%H"))

# Definizione della soglia di allarme
# Usiamo 0.5 come standard 
soglia_kpi <- 0.5

# Palette colori 
colore_primario <- "#2C3E50" 
colore_accento  <- "#E74C3C" 
colore_neutro   <- "#95A5A6" 

#-------------------------------------------------------------------------------------------------------------------------------
# Grafico: performance per macchina
#-------------------------------------------------------------------------------------------------------------------------------

analisi_guasti_reali <- trencher_data_2526 %>%
  group_by(serial_number) %>%
  summarise(
    tot_righe = n(),
    tot_anomalie = sum(anomaly, na.rm = TRUE),
    perc_anomalie = tot_anomalie / tot_righe
  ) %>%
  arrange(perc_anomalie)

analisi_guasti_reali$serial_number <- factor(analisi_guasti_reali$serial_number, 
                                             levels = analisi_guasti_reali$serial_number)

# Grafico
ggplot(analisi_guasti_reali, aes(x = serial_number, y = perc_anomalie)) +
  
  geom_col(fill = "#2C3E50", width = 0.7) +
  
  geom_text(aes(label = ifelse(perc_anomalie >= 0.01, percent(perc_anomalie, accuracy=0.1), "")), 
            angle = 90, hjust = -0.2, size = 2.5, color = "black") +
  
  # Aumentiamo il limite superiore per fare spazio al testo verticale
  scale_y_continuous(labels = percent_format(accuracy = 0.1), 
                     expand = c(0, 0), 
                     limits = c(0, max(analisi_guasti_reali$perc_anomalie) * 1.25)) + 
  
  labs(title = "Tasso di guasto reale per unità operativa",
       subtitle = "Percentuale di anomalie registrate rispetto al tempo di utilizzo totale",
       x = "ID (serialnumber)",
       y = "Percentuale anomalie registrate (%)") +
  
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    
    # Etichette asse X
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 9, face="bold")
  )

#-------------------------------------------------------------------------------------------------------------------------------
# Grafico 2: analisi oraria
#-------------------------------------------------------------------------------------------------------------------------------

# Gestione orario
trencher_data_2526$timestamp_dt <- as.POSIXct(trencher_data_2526$timestamp, 
                                              format = "%Y-%m-%dT%H:%M:%S", 
                                              tz = "UTC")
trencher_data_2526$ora_giorno <- as.numeric(format(trencher_data_2526$timestamp_dt, "%H"))

rischio_orario <- trencher_data_2526 %>%
  filter(!is.na(ora_giorno)) %>% 
  group_by(ora_giorno) %>%
  summarise(
    # Calcoliamo la % di volte in cui c'è stato un guasto reale
    tasso_reale = mean(anomaly, na.rm = TRUE)
  ) %>%
  ungroup()

# Grafico
ggplot(rischio_orario, aes(x = ora_giorno, y = tasso_reale)) +
  
  # Fascia gialla: avvio operativo (sfondo)
  annotate("rect", xmin = 6, xmax = 9, ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "#F39C12") +
  annotate("text", x = 7.5, y = Inf, label = "Avvio\nOperativo", 
           color = "#D35400", fontface = "bold", vjust = 1.5, size = 4) +
  
  # Colonne blu: tasso di guasto medio 
  geom_col(fill = "#3498db", alpha = 0.8, width = 0.7) +
  
  scale_x_continuous(breaks = seq(0, 23, 1), 
                     limits = c(-0.5, 23.5), 
                     expand = c(0, 0)) +        
  
  # Scala Y in percentuale 
  scale_y_continuous(labels = percent_format(accuracy = 0.1), 
                     expand = c(0, 0),
                     limits = c(0, max(rischio_orario$tasso_reale) * 1.1)) + # +10% spazio sopra
  
  labs(title = "Distribuzione oraria dei guasti in media",
       subtitle = "Frequenza storica delle anomalie registrate per fascia oraria",
       x = "Ora del giorno",
       y = "Frequenza guasti reali (%)") +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.text.x = element_text(size = 9, angle = 0),
    axis.text.y = element_text(face="bold")
  )
#-------------------------------------------------------------------------------------------------------------------------------
# Grafico: monitoraggio temporale
#-------------------------------------------------------------------------------------------------------------------------------


# SELEZIONE DATI TEST (Seriale 1318 - Anno 2025)
df_test_speciale <- trencher_data_2526 %>%
  mutate(Data = as.Date(ymd_hms(timestamp))) %>%
  filter(serial_number == "1318" & year(Data) == 2025)

# Gestione fattori 
df_test_speciale$gear_mode <- factor(df_test_speciale$gear_mode, levels = levels(dati_TRAIN$gear_mode))


# m_mean
df_test_speciale$Prob_Mean <- predict(m_mean, newdata = df_test_speciale, type = "response")

# m_knn
# Se manca la colonna anomaly, la creiamo fittizia per far andare tutto
if(!"anomaly" %in% names(df_test_speciale)) df_test_speciale$anomaly <- 0

# Prepariamo i dati usando lo scaler del training
knn_data_test <- prep_knn_data(df_test_speciale, features_knn, scaler_model = train_ready$scaler)

# Predizione Probabilistica
pred_knn_speciale <- knn(train = X_train_knn, 
                         test  = knn_data_test$data, 
                         cl    = Y_train_knn, 
                         k     = best_k, 
                         prob  = TRUE)

probs_vincitore <- attr(pred_knn_speciale, "prob")
# Convertiamo in probabilità di guasto 
df_test_speciale$Prob_KNN <- ifelse(pred_knn_speciale == "1", probs_vincitore, 1 - probs_vincitore)

# Aggregazione
df_daily <- df_test_speciale %>%
  group_by(Data) %>%
  summarise(
    Raw_Mean = mean(Prob_Mean, na.rm = TRUE),
    Raw_KNN  = mean(Prob_KNN,  na.rm = TRUE)
  ) %>% ungroup()

# Normaliziamo
normalize_01 <- function(x) {
  if(max(x) - min(x) == 0) return(x)
  return((x - min(x)) / (max(x) - min(x)))
}

df_daily$Norm_Mean <- normalize_01(df_daily$Raw_Mean)
df_daily$Norm_KNN  <- normalize_01(df_daily$Raw_KNN)

# Grafico
ggplot(df_daily, aes(x = Data)) +
  
  # m_mean (rosso)
  geom_smooth(aes(y = Norm_Mean), method = "loess", span = 0.3, se = FALSE, color = "#b30000", size = 1.2) +    
  
  # m_knn (blu)
  geom_smooth(aes(y = Norm_KNN),  method = "loess", span = 0.3, se = FALSE, color = "#003366", size = 1.2) +    
  
  scale_x_date(date_breaks = "1 month", date_labels = "%d/%m") +
  
  scale_y_continuous(name = "Probabilità di guasto", limits = c(0, 1.05)) + 
  
  labs(title = "Analisi  seriale 1318 anno 2025", 
       subtitle = "Analisi predittiva: m_mean (Rosso) vs m_knn (Blu)", 
       x = "Tempo") +
  
  theme_minimal() +
  theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 11, face = "italic", hjust = 0.5, color = "gray30"))
#-------------------------------------------------------------------------------------------------------------------------------

# SHINY APP

#-------------------------------------------------------------------------------------------------------------------------------

# Definiamo l'interfaccia utente 
ui <- fluidPage(
  
  # Stile CSS per rendere belli i box colorati
  tags$head(
    tags$style(HTML("
      .risk-box {
        padding: 20px;
        border-radius: 10px;
        text-align: center;
        color: white;
        font-weight: bold;
        font-size: 24px;
        margin-top: 20px;
        box-shadow: 3px 3px 10px rgba(0,0,0,0.2);
      }
      .error-msg {
        color: red;
        font-weight: bold;
      }
    "))
  ),
  
  titlePanel("Predittore rischio anomalie"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Inserisci i parametri operativi"),
      
      # Input pressione con errore
      numericInput("input_mean", 
                   "Pressione Media (bar):", 
                   value = 10, min = 0, max = 40, step = 0.5),
      helpText("Range accettato: 0 - 40 bar"),
      
      # Input deviazione standard 
      numericInput("input_std", 
                   "Instabilità (Dev. Std):", 
                   value = 1, min = 0, step = 0.1),
      
      # Input marcia (menu a tendina)
      selectInput("input_gear", 
                  "Modalità Marcia (Gear Mode):", 
                  choices = sort(unique(trencher_data_2526$gear_mode)), 
                  selected = 0),
      
      br(),
      actionButton("calcola", "Calcola rischio", class = "btn-primary", width = "100%")
    ),
    
    mainPanel(
      h3("Risultato predizione"),
      hr(),
      
      # Qui mostreremo il box colorato
      uiOutput("risultato_ui"),
      
      br(),
      textOutput("dettagli_tecnici")
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # Variabile reattiva per salvare il risultato
  predizione <- reactiveVal(NULL)
  errore_input <- reactiveVal(NULL)
  
  observeEvent(input$calcola, {
    
    # Controllo errori 
    if (input$input_mean < 0 || input$input_mean > 40) {
      errore_input("La pressione media deve essere compresa tra 0 e 40 bar")
      predizione(NULL)
      return() # Ferma il calcolo
    } else {
      errore_input(NULL)
    }
    
    if (input$input_std < 0) {
      errore_input("La deviazione standard non può essere negativa")
      predizione(NULL)
      return()
    }
    
    # Creiamo un dataframe di una sola riga con i dati inseriti
    nuovi_dati <- data.frame(
      dig_rear_lh_mean = input$input_mean,
      dig_rear_lh_std  = input$input_std,
      gear_mode        = factor(input$input_gear, levels = levels(factor(trencher_data_2526$gear_mode))),
      anomaly = 0 # Fittizio, serve solo per model.matrix
    )
    
    # Creiamo la matrice X per questa singola riga
    X_new <- model.matrix(formula_start, data = nuovi_dati)
    
    # Gestione colonne mancanti (se beta_medi ha più colonne)
    nomi_beta <- names(beta_medi)
    nomi_X    <- colnames(X_new)
    
    colonne_mancanti <- setdiff(nomi_beta, nomi_X)
    if(length(colonne_mancanti) > 0) {
      X_new_df <- as.data.frame(X_new)
      X_new_df[colonne_mancanti] <- 0
      X_new <- as.matrix(X_new_df)
    }
    
    # Riordiniamo le colonne
    X_new <- X_new[, nomi_beta, drop=FALSE]
    
    # Logit
    logit <- X_new %*% beta_medi
    prob <- as.numeric(1 / (1 + exp(-logit)))
    
    # Salviamo il risultato (in percentuale 0-100)
    predizione(prob * 100)
  })
  
  # Interfaccia output
  output$risultato_ui <- renderUI({
    
    # Se c'è un messaggio di errore, mostralo in rosso
    if (!is.null(errore_input())) {
      return(div(class = "error-msg", errore_input()))
    }
    
    # Se non è stato ancora calcolato nulla, non mostrare niente
    valore <- predizione()
    if (is.null(valore)) return(NULL)
    
    # Colori per i risultati
    if (valore < 10) {
      colore <- "#3498db" 
      messaggio <- "Rischio basso"
    } else if (valore >= 10 && valore < 25) {
      colore <- "#2ecc71" 
      messaggio <- "Rischio medio basso"
    } else if (valore >= 25 && valore < 50) {
      colore <- "#f1c40f" # Giallo (testo nero per leggibilità)
      testo_col <- "black" 
      messaggio <- "Rischio medio"
    } else if (valore >= 50 && valore < 75) {
      colore <- "#e67e22" 
      messaggio <- "Rischio elevato"
    } else {
      colore <- "#e74c3c" 
      messaggio <- "Rischio molto elevato"
    }
    
    # Gestione colore testo (nero su giallo, bianco sugli altri)
    text_color <- if(valore >= 25 && valore < 50) "black" else "white"
    
    # Creazione Box HTML
    div(class = "risk-box",
        style = paste0("background-color:", colore, "; color:", text_color, ";"),
        paste0(messaggio, ": ", round(valore, 2), "%")
    )
  })
  
  output$dettagli_tecnici <- renderText({
    val <- predizione()
    if (!is.null(val)) {
      paste("Probabilità calcolata dal modello m_mean:", round(val, 4), "%")
    }
  })
}