###################### Carbon stock for land use classes - provinces level

######### worfkflow ############
# scarica LC a 100 m di ris, aggiornato (ESA)
# dem a 100 m
# var bioclim a 100 m
# raster stack
# valuta AOA 
# dopo aver fatto la predizione con RF a 100 m, resampling a 300 e stack con wcmc 


######## setup ##########
#setwd("/media/r_projects/sofia.prandelli2/wcmc_rail/WCMC_SOC")
setwd("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2")

#setwd("C:/Users/Sofia/PhD/Analisi/c_stock/provinces_level/") 
#setwd("~/Desktop/analisi/c_stock/")
library(geodata)
library(osmdata)
library(osmextract)
library(terra)
library(sf)
library(exactextractr)
library(ggplot2)
library(rnaturalearth)
library(dplyr)
library(tidyr)
library(rgbif)
library(maps)
library(tidyverse)
library(readxl)
library(openxlsx)
library(TNRS)
library(readr)
library(geodata)
library(randomForest)
library(viridis)
library(ranger)

#### parallelizzazione ####
library(future) # oppure library(doParallel) o library(future.apply)
library(furrr)
# parallel computing 
plan(multisession, workers=4) # per non occupare tutti i core su server, noi abbiamo 16 core

# per disattivare il parallelismo:
# plan(sequential)  # esecuzione su un solo core

######## WCMC raster #########
# Filtering the dataset in gee: 
wcmc_rast <- rast("/media/r_projects/sofia.prandelli2/wcmc_rail/WCMC_italy.tif")
# wcmc_df <- as.data.frame(wcmc_rast, xy = TRUE) #convert raster to spat points df
# coordinates(wcmc_df) <- c("x", "y") #convert spatial points df to spat object
# wcmc_sdf <- st_as_sf(wcmc_df) #convert to sf object
wcmc_rast


######## Italian regions and borders #########
# https://www.paulamoraga.com/tutorial-open-spatial-data/#:~:text=For%20example%2C%20the%20worldclim_country(),codes%20of%20the%20world%20countries
#borders <- ne_countries(type = "countries", country = "Italy", scale = "medium", returnclass = "sf")
regions <- rnaturalearth::ne_states("Italy", returnclass = "sf")

ggplot() +
  geom_sf(data = regions, aes(color=region)) +
  theme_minimal()+
  geom_sf_text(data=regions, aes(label=postal), color="black", size=1, check_overlap = TRUE) +
  coord_sf()
#ggsave("province_ita.png", width=7, height=14)

er <- regions %>% filter(region=="Emilia-Romagna")
ext_er <- ext(er)

####### non usato - ESA LC 2009 300 m res ###### 
# GlobCover 2009 is a global land cover map based on ENVISAT's Medium Resolution Imaging Spectrometer (MERIS) Level 1B data acquired in full resolution mode with a spatial resolution of approximately 300 meters.
# cropped from gee, resolution of 300 m. We'll create a stack with wcmc_rast in order to obtain backwards the landcover types associated with the carbon stock value in a given pixel
esalc <- rast("/media/r_projects/sofia.prandelli2/esa_LC_300m.tif")

#### non usato - CLC rasterizzato 300 m res (da shapefile) ####
clc_rast <- rast("/media/r_projects/sofia.prandelli2/wcmc_rail/WCMC_SOC/SOC_MODEL_4/clc_rast_300m.tif")


###### Corine LC 2018 100 m res  ######
# scaricato da GEE, tagliato sull'italia e con crs 4326
CLC <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/corineIII_ita.tif")
res(CLC)
freq(CLC)

##### rimuovi tutti valori 0 = non classificati


####### DEM ######
# download da Geomorphe90 - 90 m res
DEM <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/DEM_ita.tif")
res(DEM)
crs(DEM)

######## WORLDCLIM VARIABLES #########
# Tramite Geodata package, res 1 km (0.08333333 minutes of a degree)
worldclim_bio_ita <- worldclim_country("Italy", res=0.002694946, var="bio", path=tempdir(), version="2.1")
res(worldclim_bio_ita)
crs(worldclim_bio_ita)
ext(worldclim_bio_ita)

# downscaling --> non fatto alla fine, facciamo stack delle variabili con ris diverse
#worldclim_bio_riscal <- resample(worldclim_bio_ita, clc_rast, method = "bilinear")

#bio_var_df <- as.data.frame(worldclim_bio_ita, xy=T)

# considero solo variabili più utilizzate e significative nella modellazione ecologica e pedologica, che rappresentano bene condizioni climatiche medie + stagionalità
# evitando collinearità tra variabili
bio_selected <- subset(worldclim_bio_ita, c("wc2.1_30s_bio_1", "wc2.1_30s_bio_4", "wc2.1_30s_bio_10", "wc2.1_30s_bio_11", "wc2.1_30s_bio_12", "wc2.1_30s_bio_15"))

names(bio_selected) <- c("AnnualMeanTemperature", "TemperatureSeasonality", "MeanTemperatureofWarmestQuarter",
                         "MeanTemperatureofColdestQuarter", "AnnualPrecipitation", "PrecipitationSeasonality")

######## Info worldclim
ext(bio_selected) 
ext(CLC) <- ext(bio_selected)
if (crs(bio_selected) == crs(CLC)) {
  print("same CRS")} else {print("different CRS")} 

# rast dimensions
nrows <- nrow(worldclim_bio_ita)
ncols <- ncol(worldclim_bio_ita)

####### SOC emilia-romagna #####
# Valori stimati di Carbonio Organico stoccato nel suolo da 0 a 30 cm 
# https://ambiente.regione.emilia-romagna.it/it/geologia/suoli/proprieta-e-qualita-dei-suoli/carbonio-organico-immagazzinato-nei-suoli
# per scaricamento: https://datacatalog.regione.emilia-romagna.it/catalogCTA/dataset/r_emiro_2023-08-09t162508 
# unità di misura: Mg/Ha cioè tonnes/Ha
soc_er <- rast("/media/r_projects/sofia.prandelli2/wcmc_rail/WCMC_SOC/C_org_stock_0_30_cm_EmiliaRomagna/SOC_STOCK_0_30.tif")
soc_er <- project(soc_er, "epsg:4326")
crs(soc_er)
res(soc_er) # initial resolution of soc_er = 0.001x0.001 --> we resampled to.. 100m? NO! usiamo la res degli altri raster, circa 250/300 m
#soc_er <- resample(soc_er, clc_rast, method="bilinear") # weighted average of 4 pixels in the original image nearest to the new pixel location
soc_er_df <- as.data.frame(soc_er, xy=T)

names(soc_er_df)[3] <- "SOC"
plot_er <- ggplot()+
  geom_raster(data=soc_er_df, aes(x=x, y=y, fill=SOC)) +
  scale_fill_viridis_c(name = "SOC (Mg/Ha)", na.value = "transparent") +
  coord_fixed() +
  labs(title = "Estimation of Soil Organic Carbon Stock. Emilia-Romagna Region, 2023",
       subtitle="Tonnes of SOC per Ha at 0-30 cm depth")+
  theme_minimal()
ggsave("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/SOC_stock_ER_100mres.png", width=12, height=7)

###### DA CARICARE ANCHE ACCURATEZZA DELLE STIME

#### Crop su regione ER di tutti i raster ####
#er <- regions %>% filter(region=="Emilia-Romagna")
#ext_er <- ext(er)
er_vect <- vect(er)
# Crop + mask su ciascun raster predittore e target
soc_er_cut <- mask(crop(soc_er, er_vect), er_vect)
clc_rast_er <- mask(crop(CLC, er_vect), er_vect)
elev_cut <- mask(crop(DEM, er_vect), er_vect)
bio_cut <- mask(crop(bio_selected, er_vect), er_vect)

######## resample per allineare tutti i rast
soc_er_cut <- resample(soc_er_cut, clc_rast_er)
elev_cut <- resample(elev_cut, clc_rast_er)
bio_cut  <- resample(bio_cut, clc_rast_er)

ext(bio_cut)
crs()
res()

##### Stack dei raster su er: raster finale "stack_train" ####
stack_train <- c(soc_er_cut, clc_rast_er, elev_cut, bio_cut)
names(stack_train) <- c("SOC", "CorineLC", "Elevation", "AnnualMeanTemperature", "TemperatureSeasonality", "MeanTemperatureofWarmestQuarter", "MeanTemperatureofColdestQuarter", "AnnualPrecipitation", "PrecipitationSeasonality") #bioclim: 1 4 10 11 12 15
res(stack_train)

###### Save and import stack finale stack_train_100m_res (solo su er) #####
#writeRaster(stack_train, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/stack_train_100m_res.tif", overwrite=T)
stack_train_100m_res <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/stack_train_100m_res.tif")
res(stack_train_100m_res) # 0.0009

#########################
###### Predizione valori SOC a scala nazionale tramite Random Forest ######
# robusto, non lineare, ideale per dati spaziali rumorosi
library(randomForest)

###### PREPARA DATI TRAINING ####
# Converti in df
df_emr <- as.data.frame(stack_train_100m_res, xy=FALSE, na.rm=T) %>%  #334917 obs
  # Rimuovi valori non validi
  filter(!is.na(CorineLC), 
         CorineLC != 0,  # impo
         !is.na(SOC),
         !is.na(Elevation))

# Fattorizza ESA
df_emr$"CorineLC" <- as.factor(df_emr$"CorineLC")

unique(df_emr$CorineLC)
# [1] 211 112 311 213 324 333 331 511 121 411 132 131 122 111 231 242 221 222 141 142 512 243 124 133 313 312 321 241
# [29] 521 212 421 332 422 523 223
# 35 Levels

# rimuovi classi di land use in cui non c'è suolo: classi altamente artificiali e acquatiche
no_soil <- c(111,112,121,122,123,124,511,512,521,522,523)

df_emr_soilclasses <- df_emr %>% filter(!(CorineLC %in% no_soil))


##### Visualizza relazione tra SOC in ER e variabili considerate - DA FAREEEEE ######
# Separa variabili numeriche da variabile fattore(ESA)
num_vars <- c("Elevation", "AnnualMeanTemperature", "TemperatureSeasonality", "MeanTemperatureofWarmestQuarter",
              "MeanTemperatureofColdestQuarter", "AnnualPrecipitation", "PrecipitationSeasonality")

# Plot 1: Curva di SOC rispetto alle variabili numeriche
df_num <- df_emr_soilclasses %>% # o df_emr_soilclasses
  select(SOC, all_of(num_vars)) %>%
  pivot_longer(cols = all_of(num_vars), names_to = "variable", values_to = "value")

plot_numeric <- ggplot(df_num, aes(x = value, y = SOC)) +
  geom_point(alpha = 0.2, size = 0.5) +
  geom_smooth(method = "loess", se = TRUE, color = "blue") +
  facet_wrap(~variable, scales = "free_x", ncol = 2) +
  theme_minimal() +
  labs(title = "Relazione tra SOC e variabili climatiche/topografiche",
       x = "Valore predittore",
       y = "SOC (Mg/ha)") +
  theme(strip.text = element_text(face = "bold"))
ggsave("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/SOC_numeric_variables.png", plot=plot_numeric, width=12, height=7)

# Plot 2: SOC + CLC (categorico)

#Calcola la mediana SOC per ciascuna classe
soc_medians <- df_emr_soilclasses %>%
  group_by(CorineLC) %>%
  summarise(median_SOC = median(SOC, na.rm = TRUE))
# Aggiungi valori mediani al df
df_emr_soilclasses <- df_emr_soilclasses %>%
  left_join(soc_medians, by = "CorineLC")

plot_categorical <- ggplot(df_emr_soilclasses, aes(x =CorineLC, y = SOC, fill = median_SOC)) +
  #geom_violin(trim = FALSE, alpha = 0.6, fill="skyblue") +
  #geom_jitter(width = 0.1, alpha=0.1) +
  geom_boxplot(outlier.size = 0.1) + #, fill = "skyblue") +
  theme_minimal() +
  scale_fill_viridis_c(option = "D", name = "SOC values", direction = 1) +
  labs(title = "SOC values distributions per Land Use in Emilia-Romagna Region",
       x = "Corine Land Cover",
       y = "SOC (Mg/Ha)")
ggsave("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/SOC_categorical_var.png", width=12, height=7)

print(plot_numeric)
print(plot_esa)


#### MODELLO RF #####

# per parallelizzazione
#install.packages("ranger")

set.seed(42)
# rf_model_permutation <- ranger(
#   formula = SOC ~ .,
#   data = df_emr,
#   num.trees = 500,
#   importance = "permutation",  # "impurity" o "permutation" se serve un confronto accurato dell'importanza tra variabili, ma permutation è più lenta
#   # quindi --> possiamo allenare il modello con importance = "impurity" per testare e ottimizzare
#   # Quando ho modello finale, rifaccio il training con importance = "permutation" per una stima più accurata delle variabili importanti
#   keep.inbag = TRUE,
#   num.threads = 4  # quanti core usare
# )

# rf_model_permutation2 <- ranger(
#   SOC ~ .,
#   data = df_emr, # df_emr o df_emr_soilclasses
#   num.trees = 500,
#   importance = "permutation",
#   num.threads = 4,
#   keep.inbag = FALSE # piu leggero, keep.inbag=T memorizza info per ogni albero e campione
# )

rf_model_permutation_soilclasses <- ranger(
  SOC ~ .,
  data = df_emr_soilclasses, # df_emr o df_emr_soilclasses
  num.trees = 500,
  importance = "permutation",
  num.threads = 4,
  keep.inbag = FALSE # piu leggero, keep.inbag=T memorizza info per ogni albero e campione
)

#### save and upload MODEL ####
#saveRDS(rf_model_permutation, file = "rf_model_permutation.rds")
#rf_modeL_permutat <- readRDS("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/rf_model_permutation.rds")

#saveRDS(rf_model_permutation2, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/rf_model_permutation_light.rds")
#rf_model_permutation2 <- readRDS("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/rf_model_permutation_light.rds")

saveRDS(rf_model_permutation_soilclasses, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/rf_model_permutation_soilclasses.rds")
rf_model_permutation_soilclasses <- readRDS("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/rf_model_permutation_soilclasses.rds")


#### Risultati modello rf_model_permutation_soilclasses ##########
print(rf_model_permutation_soilclasses)
# Ranger result
# 
# Call:
#   ranger(SOC ~ ., data = df_emr_soilclasses, num.trees = 500, importance = "permutation",      num.threads = 4, keep.inbag = FALSE) 
# 
# Type:                             Regression 
# Number of trees:                  500 
# Sample size:                      2241150 
# Number of independent variables:  8 
# Mtry:                             2 
# Target node size:                 5 
# Variable importance mode:         permutation 
# Splitrule:                        variance 
# OOB prediction error (MSE):       157.5806 
# R squared (OOB):                  0.798417 

rf_model_permutation_soilclasses$variable.importance
# CorineLC                       Elevation           AnnualMeanTemperature          TemperatureSeasonality 
# 61.65778                       520.09824                       175.66778                       354.90870 
# MeanTemperatureofWarmestQuarter MeanTemperatureofColdestQuarter             AnnualPrecipitation        PrecipitationSeasonality 
# 239.38153                       112.04553                       308.31121                       205.51275 

var_imp_perm_soilclasses <- ranger::importance(rf_model_permutation_soilclasses)


var_imp_perm_df_soilclasses <- data.frame(
  Variable = names(var_imp_perm_soilclasses),
  Importance = as.numeric(var_imp_perm_soilclasses)
)

var_imp_perm_df_soilclasses$Percentage <- 100 * var_imp_perm_df_soilclasses$Importance / sum(var_imp_perm_df_soilclasses$Importance)
var_imp_perm_df_soilclasses <- var_imp_perm_df_soilclasses[order(var_imp_perm_df_soilclasses$Percentage, decreasing=T), ] # Ordina per impo

plot_var <- ggplot(var_imp_perm_df_soilclasses, aes(x = reorder(Variable, Percentage), y = Percentage, fill = Percentage)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_viridis(option = "D", direction = -1) +
  labs(title = "Variable importance (Impurity)",
       x = "Variabile",
       y = "Percentage") +
  theme_minimal()
ggsave("RF_var_imp_soilclasses.png", width=12, height=7)


###### Stack a livello ita: corine lc + elev + worldclim ####
####### stack STACK_NATIONAL_100m ####
no_soil <- c(111,112,121,122,123,124,511,512,521,522,523)

CLC_soil <- CLC  # template 100 m

# porta a NA tutto ciò che non vuoi (0 e no_soil)
CLC_soil <- ifel(CLC_soil == 0, NA, CLC_soil)
CLC_soil <- ifel(CLC_soil %in% no_soil, NA, CLC_soil)

# (opzionale) se vuoi maschera binaria
soil_mask <- !is.na(CLC_soil)   # TRUE dove suolo

# DEM e bio continuo -> bilinear
DEM_onCLC <- resample(DEM, CLC, method = "bilinear")
bio_onCLC <- resample(bio_selected, CLC, method = "bilinear")

DEM_soil <- mask(DEM_onCLC, CLC_soil) # mette NA dove CLC_soil è NA
bio_soil <- mask(bio_onCLC, CLC_soil)

stack_national100 <- c(CLC_soil, DEM_soil, bio_soil)
names(stack_national100)[1:2] <- c("CorineLC", "Elevation")

#names(stack_national100)[1:2] <- c("CorineLC", "Elevation")#, paste0("bio"), c(1,4,10,11,12,15)))
is.factor(stack_national100$CorineLC) # false
stack_national100$CorineLC <- as.factor(stack_national100$CorineLC)

#### Save and IMPORT national raster stack
#writeRaster(stack_national100, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/STACK_NATIONAL_100m.tif")#, overwrite=TRUE)
#stack_national100 <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/STACK_NATIONAL_100m.tif")


###### rimuovi classi senza suolo e classi non presenti in emilia romagna #########
#CLC deve essere coerente con le classi nel training
# stack_national ha 43 classi su 44, mentre df_emr presenta 35 classi di land use

#no_soil <- c(111,112,121,122,123,124,511,512,521,522,523)

# livelli LC visti nel training (solo soil-classes, già filtrate)
train_lvls <- sort(unique(as.integer(as.character(df_emr_soilclasses$CorineLC))))

# maschera unica: TRUE dove va escluso
mask_exclude <- #(stack_national100$CorineLC %in% no_soil) |
  !(stack_national100$CorineLC %in% train_lvls)

# applica NA a TUTTI i layer dove mask_exclude è TRUE
stack_national100 <- mask(stack_national100, mask_exclude, maskvalues = 1)
res(stack_national100)

#### salva stack_national100 FINALE senza classi non presenti in ER e senza suolo ####
#writeRaster(stack_national100, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL_STACK_NATIONAL_100m.tif")
FINAL_stack_national100 <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/FINAL_STACK_NATIONAL_100m.tif")


#### Predizione su tutta Italia ####

#### Escludi classi non presenti in ER
#valid_levels <- levels(df_emr$CorineLC)
#stack_national100$CorineLC[!stack_national100$CorineLC %in% valid_levels] <- NA

#### predizione
#soc_pred_italy <- predict(stack_national100, rf_model_permutation2, type = "response", na.rm = TRUE)
plot(soc_pred_italy, main = "Predicted SOC (Tonnes/Ha)")

#### PREDIZIONE ESCLUDENDO CLASSI SENZA SUOLO - PREDIZIONE 100 M RES - DEFINITIVA!!! ####
# library(ranger) # library(terra)
pred_fun <- function(model, data) {
  predict(model, data = data)$predictions
}

soc_pred_italy_soilclasses <- terra::predict(
  FINAL_stack_national100,
  rf_model_permutation_soilclasses,
  fun = pred_fun,
  na.rm=T,
  filename = "FINAL_SOC_pred_Italy_100m_soilclasses.tif",
  overwrite=T
)

#soc_pred_italy_soilclasses <- predict(FINAL_stack_national100, rf_model_permutation_soilclasses, type = "response", na.rm=T) # questo non usato 

plot(soc_pred_italy_soilclasses, main = "Predicted SOC (Tonnes/Ha)")
res(soc_pred_italy_soilclasses) #0.0008983153 0.0008983153

#### plot predizione ######
soc_pred_ita_df <- as.data.frame(soc_pred_italy_soilclasses, xy = TRUE, na.rm = TRUE) # soc_pred_italy_soilclasses OR soc_pred_italy
names(soc_pred_ita_df)[3] <- "SOC"
pp <- ggplot()+
  geom_raster(data=soc_pred_ita_df, aes(x=x, y=y, fill=SOC)) +
  scale_fill_viridis_c(name = "SOC (Mg/Ha)", na.value = "transparent") +
  coord_fixed() +
  labs(title = "Estimation of Soil Organic Carbon in the Italian Territory - RF model",
       subtitle="Tonnes of SOC per Ha at 0-30 cm depth")+
  theme_minimal()
ggsave("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/SOC_ITA_prediction_SOILCLASSES.png", width=12, height=7)

#### verifiche ####
plot(is.na(soc_pred_italy_soilclasses), main = "Missing values in predicted SOC values")
plot(is.na(DEM), main = "Missing values in elevation")
plot(is.na(bio_selected), main = "Missing in bioclimatic variables")
plot(is.na(CLC), main = "Missing Corine Landcover")

levels(df_emr_soilclasses$CorineLC)


# Dove almeno una variabile è NA
missing_mask <- app(stack_national100_2, fun=function(...) any(is.na(c(...))))
plot(missing_mask, main = "Zone con dati predittori mancanti")

# Intervallo di confidenza 95% – via standard deviation across trees
pred_all <- predict(stack_national100_2, rf_model_3, type="response", predict.all=TRUE)
pred_matrix <- pred_all$individual
pred_sd <- app(pred_matrix, 1, sd, na.rm=TRUE)

# Calcolo limiti intervallo di confidenza
ci_lower <- soc_pred - 1.96 * pred_sd
ci_upper <- soc_pred + 1.96 * pred_sd

#### ESPORTA RASTER soc_pred_italy e soc_pred_italy_soilclasses #####
#writeRaster(soc_pred_italy_soilclasses, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/FINAL_soc_pred_ita2.tif")
#soc_pred_it <- rast("/media/r_projects/sofia.prandelli2/wcmc_rail/WCMC_SOC/data/SOC_pred_italy.tif")

#writeRaster(soc_pred_italy_soilclasses, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/soc_pred_italy_soilclasses.tif")
soc_pred_italy_soilclasses <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/FINAL_SOC_pred_Italy_100m_soilclasses.tif")

##### Valutazione quantitativa del modello - confronto predizione vs training set #####
df_emr_soilclasses$predicted <- predict(rf_model_permutation_soilclasses)
# scatter plot
scatterplot_pred <- ggplot(df_emr_soilclasses, aes(x = SOC, y = predicted)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
  labs(x = "Observed SOC (Mg/ha)", y = "Predicted SOC (Mg/ha)",
       title = "Observed vs Predicted SOC on Training Data") +
  theme_minimal()
ggsave(scatterplot_pred, "scatterplot_observed_predicted.png", width=12, height=7)

##### cross validation
library(caret)
set.seed(42)

ctrl <- trainControl(method = "cv", number = 5)

cv_model <- train(
  SOC ~ ., data = df_emr_soilclasses,
  method = "rf",
  trControl = ctrl,
  ntree = 500,
  importance = TRUE
)

print(cv_model)

#### indicatori statistici chiave
obs <- df_emr_soilclasses$SOC
pred <- df_emr_soilclasses$predicted
# R squared
rsq <- cor(obs, pred)^2
# RMSE
rmse <- sqrt(mean((obs - pred)^2))
# MAE
mae <- mean(abs(obs - pred))
# Output
cat("R² =", rsq, "\nRMSE =", rmse, "\nMAE =", mae)


######## OGGETTI DA RICARICARE ######
wcmc_rast <- rast("/media/r_projects/sofia.prandelli2/wcmc_rail/WCMC_italy.tif")
regions <- rnaturalearth::ne_states("Italy", returnclass = "sf")
er <- regions %>% filter(region=="Emilia-Romagna")
ext_er <- ext(er)
er_vect <- vect(er)

stack_train_100m_res <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/stack_train_100m_res.tif")
df_emr_soilclasses
rf_model_permutation_soilclasses <- readRDS("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/rf_model_permutation_soilclasses.rds")
FINAL_stack_national100 <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/FINAL_STACK_NATIONAL_100m.tif")
soc_pred_italy_soilclasses <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/FINAL_SOC_pred_Italy_100m_soilclasses.tif")


####### AOA ####
# https://cran.r-project.org/web/packages/CAST/vignettes/cast04-AOA-tutorial.html 
install.packages("CAST")
library(CAST)

packageVersion("CAST")
#remotes::install_github("HannaMeyer/CAST")

clim_vars <- c(
  "Elevation",
  "AnnualMeanTemperature",
  "TemperatureSeasonality",
  "MeanTemperatureofWarmestQuarter",
  "MeanTemperatureofColdestQuarter",
  "AnnualPrecipitation",
  "PrecipitationSeasonality"
)

##### stack_train deve avere stessi predittori climatici (elevation+bioclim) su ER
train_aoa <- as.data.frame(stack_train_100m_res[[clim_vars]], na.rm=T)

##### subset dello stack utilizzato per predire soc a livello italiano
new_data_aoa <- rast("/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/FINAL_STACK_NATIONAL_100m.tif")
newdata_aoa <- new_data_aoa[[clim_vars]]

# 1) variabili in comune (solo climatiche + elev, escludendo LC)
vars <- intersect(names(train_aoa), names(newdata_aoa))
vars <- as.character(vars)

# 2) pesi da ranger (permutation importance)
imp <- rf_model_permutation_soilclasses$variable.importance

wvec <- imp[vars]
wvec[is.na(wvec)] <- 0
stopifnot(sum(wvec) > 0)
# normalizza
wvec <- wvec / sum(wvec)

# 3) FORMATO GIUSTO per CAST: dataframe 1 riga, colonne = vars
w_df1 <- as.data.frame(t(wvec))
colnames(w_df1) <- vars

# 4) CV folds (quick random; poi si puo fare spatial)
set.seed(1)
CVtest <- sample(rep(1:5, length.out = nrow(train_aoa)))

#### se CAST::aoa troppo lenta con train_aoa, faccio campionamento stratificato nello spazio dei predittori: train_aoa_s #### 
set.seed(1)
X <- scale(train_aoa[, vars])

# 100 cluster ambientali
k <- 100
cl <- kmeans(X, centers = k, iter.max = 50)
train_aoa$cluster <- cl$cluster
n_target <- 100000
per_cluster <- ceiling(n_target / k)

idx_by_cluster <- split(seq_len(nrow(train_aoa)), train_aoa$cluster)

idx <- unlist(lapply(idx_by_cluster, function(ii) {
  if (length(ii) <= per_cluster) ii else sample(ii, per_cluster)
}), use.names = FALSE)

if (length(idx) > n_target) idx <- sample(idx, n_target)

train_aoa_s <- train_aoa[idx, vars]
CVtest_s <- CVtest[idx]

#### 5) fn AOA #### 
aoa_out <- CAST::aoa(
  newdata = newdata_aoa[[vars]],
  train = train_aoa_s, #train_aoa[, vars, drop = FALSE],
  variables = vars,
  weight = w_df1,
  CVtest = CVtest_s,
  LPD = FALSE, # disattiva LPD: troppo lento
  verbose = TRUE
)

str(vars)
head(vars)
str(w_df)
table(fold_id)


########### AOA SU GRIGLIA PIù GROSSA #######
res(newdata_aoa)

newdata_aoa_coarse <- aggregate(newdata_aoa, fact = 3, fun = mean, na.rm = TRUE)
res(newdata_aoa_coarse)

stack_train_300m_res <- aggregate(stack_train_100m_res, fact = 3, fun = mean, na.rm = TRUE)
train_aoa_coarse <- as.data.frame(stack_train_300m_res[[clim_vars]], na.rm=T)

set.seed(1)
X <- scale(train_aoa_coarse[, vars])
# 100 cluster ambientali
k <- 100
cl <- kmeans(X, centers = k, iter.max = 50)
train_aoa_coarse$cluster <- cl$cluster
n_target <- 100000
per_cluster <- ceiling(n_target / k)

idx_by_cluster <- split(seq_len(nrow(train_aoa_coarse)), train_aoa_coarse$cluster)

idx <- unlist(lapply(idx_by_cluster, function(ii) {
  if (length(ii) <= per_cluster) ii else sample(ii, per_cluster)
}), use.names = FALSE)

if (length(idx) > n_target) idx <- sample(idx, n_target)

train_aoa_coarse_s <- train_aoa_coarse[idx, vars]
CVtest_s <- CVtest[idx]

#### var importance
imp <- rf_model_permutation_soilclasses$variable.importance
wvec <- imp[vars]; wvec[is.na(wvec)] <- 0
wvec <- wvec / sum(wvec)
w_df1 <- as.data.frame(t(wvec))
colnames(w_df1) <- vars

##### calcolo AOA sul raster coarse ####
aoa_out_coarse <- CAST::aoa(
  newdata   = newdata_aoa_coarse[[vars]],
  train     = train_aoa_coarse_s,
  variables = vars,
  weight    = w_df1,
  CVtest    = CVtest_s,
  LPD       = FALSE,
  verbose   = TRUE
)


plot(aoa_out_coarse)
plot(aoa_out_coarse$AOA)

aoa_out_coarse$parameters
# DI of 97939 observation 
# Predictors: Elevation AnnualMeanTemperature TemperatureSeasonality MeanTemperatureofWarmestQuarter MeanTemperatureofColdestQuarter AnnualPrecipitation PrecipitationSeasonality 
# 
# AOA Threshold: 0.04807983

saveRDS(aoa_out_coarse$parameters, "AOA_parameters.rds")

writeRaster(aoa_out_coarse, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/aoa_out_coarse.tif")

AOA_coarse <- aoa_out_coarse$AOA
#AOA_100m <- resample(AOA_coarse, soc_pred_italy_soilclasses, method="near")
writeRaster(AOA_coarse, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/AOA_coarse.tif")

###### applica mask AOA sulla Predizione ###
res(soc_pred_italy_soilclasses) # 0.0008983153 0.0008983153

es(AOA_coarse) # 0.002694946 0.002694946
soc_pred_AOA_coarse <- mask(soc_pred_italy_soilclasses, AOA_100m, maskvalues = 0)

##### calcola DI #####
DI <- aoa_out_coarse$DI
writeRaster(DI, "/media/r_projects/sofia.prandelli2/italferr/CHAPTER 2/data/FINAL/DI_AOA.tif")

plot(DI)
hist(values(DI), breaks=100)

rcl <- matrix(c(
  -Inf, 1, 1,
  1,   2, 2,
  2, Inf, 3
), ncol=3, byrow=TRUE)

DI_class <- classify(DI, rcl)


##### QUARTILI DI ######
# quantili come vettore numerico
qdf <- global(DI, fun = function(x) quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE))
q <- as.numeric(qdf[1, ])  # Q25, Q50, Q75
q  # 0.2252420 0.6294295 1.2857625

# reclassification matrix: from, to, becomes
rcl <- matrix(c(
  -Inf, q[1], 1,
  q[1], q[2], 2,
  q[2], q[3], 3,
  q[3], Inf, 4
), ncol = 3, byrow = TRUE)

DI_quartiles <- classify(DI, rcl = rcl)
plot(DI_quartiles)


######## rescale e save mappa quartili a 100 m ####
DI_quartiles_100m <- resample(DI_quartiles, soc_pred_italy_soilclasses, method="near")
plot(DI_quartiles_100m)
writeRaster(DI_quartiles_100m, "FINAL_DI_quartiles_100m.tif", overwrite=TRUE)


SOC_pred_DIquartiles <- c(soc_pred_italy_soilclasses, DI_quartiles_100m)
names(SOC_pred_DIquartiles) <- c("SOC_pred", "DI_quartile")

writeRaster(SOC_pred_DIquartiles, "SOC_pred_DIquartiles.tif", overwrite = T)

plot(SOC_pred_DIquartiles)


##### analisi descrittive #####

#### distrib SOC nazionale
global(soc_pred_italy_soilclasses, 
       function(x) quantile(x, c(.05,.25,.5,.75,.95), na.rm=TRUE))
# X5.    X25.     X50.     X75.     X95.
# lyr1 40.9427 49.4006 55.37553 77.72368 117.7709


###### SOC per classi DI: varia distribuzione SOC al crescere della dissimilarità?
soc_DI <- c(soc_pred_italy_soilclasses, DI_quartiles_100m)

# estrai come dataframe
df_soc_DI <- as.data.frame(soc_DI, na.rm=TRUE)

aggregate(lyr1 ~ DI_quartiles, data=df_soc_DI, mean)





### DI - 90 percentile (percentile nazionale) - non usato ####
thr <- global(DI, fun = function(x) quantile(x, 0.90, na.rm = TRUE))[[1]]
AOA90 <- DI <= thr
plot(AOA90)

soc_pred_AOA90 <- mask(soc_pred_italy_soilclasses, AOA90, maskvalues = 0)

##### maschera SOC con aoa_out
soc_pred_AOA <- mask(soc_pred_italy_soilclasses, aoa_out$AOA)
# se AOA è 0/1 invece che NA/1:
# soc_pred_AOA <- mask(soc_pred_italy_soil, aoa_out$AOA, maskvalues = 0)


###### 90 percentile dentro regione di training - non usato #######
# usa distribuzione del DI raster dentro regione di training come proxy
er_mask_coarse <- rasterize(er_vect, DI, field = 1)

DI_er <- mask(DI, er_mask_coarse)

DI_er <- mask(aoa_out_coarse$DI, er_mask_coarse)  # er_mask_coarse deve essere su griglia coarse
thr97 <- global(DI_er, function(x) quantile(x, 0.97, na.rm=TRUE))[[1]]

## esempio: soglie scelte (mettile tu, calcolate su training o ER)
# thr1 <- thr95
# thr2 <- thr99
# DI_class <- classify(DI, rcl = matrix(c(-Inf, thr1, 1,
#                                         thr1, thr2, 2,
#                                         thr2, Inf, 3),
#                                       ncol=3, byrow=TRUE))
AOA97_coarse <- DI <= thr97
plot(AOA97_coarse)






###############################
##### stack con WCMC ABGCB ######
### 6.  CALCOLA MEDIA SOC PER CLASSE ESA ####
ext(esalc)<- ext(soc_pred)
esalc_aligned <- project(esalc, crs(soc_pred), method = "near")
stack_soc_esa <- c(soc_pred, esalc_aligned)
names(stack_soc_esa) <- c("soc", "landcover")

df_soc_italy <- as.data.frame(stack_soc_esa, xy = FALSE, na.rm = TRUE)

# Media per classe ESA
soc_by_lc <- aggregate(df_soc_italy$soc, by = list(df_soc_italy$landcover), FUN = mean, na.rm = TRUE)
names(soc_by_lc) <- c("landcover", "soc_t_ha")

### 6. INTEGRA NEL DATASET mean_c_values_esalc ###
co2_factor <- 3.667  # conversione C → CO2

# Funzione per arricchire i dataframe provinciali di abgc
process_province <- function(df) {
  df$soc_t_ha <- soc_by_lc$soc_t_ha[match(df$landcover, soc_by_lc$landcover)]
  df$soc_t_ha[is.na(df$soc_t_ha)] <- 0
  df$C_total <- df$carbon_tonnes_per_ha + df$soc_t_ha
  df$sem_soc <- df$soc_t_ha * 0.15  # errore stimato 15%
  df$sem_total <- sqrt(df$sem_value^2 + df$sem_soc^2)
  df$CI_lower <- df$C_total - 1.96 * df$sem_total
  df$CI_upper <- df$C_total + 1.96 * df$sem_total
  df$CO2eq <- df$C_total * co2_factor
  return(df)
}

# Applica a tutte le province
mean_c_values_esalc_rf <- lapply(mean_c_values_esalc, process_province)

### 7. ESPORTA OUTPUT ###
wb <- createWorkbook()
for (prov in names(mean_c_values_esalc_rf)) {
  addWorksheet(wb, prov)
  writeData(wb, prov, mean_c_values_esalc_rf[[prov]])
}
saveWorkbook(wb, "SOC_total_CO2eq_by_province.xlsx", overwrite = TRUE)

#########################

######## Test extents provinces level ########
# Creating extents for every province
# Create a list to store SpatExtent objects for each province
province_extent_list <- list()
# Loop through each province
for (i in 1:nrow(regions)) {
  province <- regions[i, ] # selecting rows of regions df
  province_geometry <- st_geometry(province) #extract geometry
  province_bbox <- st_bbox(province_geometry) #return bounding of sf
  province_extent <- ext(province_bbox) #create SpatExtent object for the province
  province_extent_list[[i]] <- province_extent
}

# Assign region names to every SpatRaster object
for (i in 1:nrow(regions)) {
  names(province_extent_list)[i] <- regions$name[i]
}

######## Stack and crop raster stack and Worldclim ######
# Resample raster worldclim on raster stack with cubic spline interpolation method
# resample_worldclim_bio_ita <- resample(worldclim_bio_ita, corine_cop_wcmc_stack, method="cubicspline")
# writeRaster(resample_worldclim_bio_ita, "C:/Users/Sofia/PhD/Analisi/c_stock/resample_worldclim_bio_ita.tif")
# resample_worldclim_bio_ita <- rast("C:/Users/Sofia/PhD/Analisi/c_stock/resample_worldclim_bio_ita.tif")

# Stack of the 2 rasters
rasters_stack <- c(resample_worldclim_bio_ita, corine_cop_wcmc_stack)
plot(rasters_stack$`urban-coverfraction`)

######## Create a list of cropped rasters_stack #######
cropped_raster_list <- list()
# Loop through each SpatExtent object
for (i in 1:length(province_extent_list)) {
  cropped_raster <- crop(wcmc_esalc, province_extent_list[[i]]) # corine_cop_wcmc_stack
  cropped_raster_list[[i]] <- cropped_raster
}

# assign name regions to the list
for (i in 1:nrow(regions)) {
  names(cropped_raster_list)[i] <- regions$name[i]
}

### remove null values from carbon_tonnes_per_ha in cropped_raster_list
cropped_raster_list_ <- lapply(cropped_raster_list, function(r) {
  df <- as.data.frame(r, xy=F) # or T se voglio ricreare il raster
  df <- df[!is.na(df$carbon_tonnes_per_ha),]
  return(df)
})

sum(is.na(cropped_raster_list_[["Bari"]][["carbon_tonnes_per_ha"]]))

view(cropped_raster_list_$Bari)


######## Add description of ESA LC classes (23) ####
lc_descriptions <- data.frame(
  landcover=c(11,14,20,30,40,50,60,70,90,100,110,120,130,140,150,160,170,180,190,200,210,220,230),
  description=c(
    "Post-flooding or irrigated croplands",
    "Rainfed croplands",
    "Mosaic cropland (50-70%)/ vegetation (grassland, shrubland, forest) (20-50%)",
    "Mosaic vegetation (grassland, shrubland, forest) (50-70%) / cropland (20-50%)",
    "Closed to open (>15%) broadleaved evergreen and/or semi-deciduous forest (>5m)",
    "Closed (>40%) broadleaved deciduous forest (>5m)",
    "Open (15-40%) broadleaved deciduous forest (>5m)",
    "Closed (>40%) needleleaved evergreen forest (>5m)",
    "Open (15-40%) needleleaved deciduous or evergreen forest (>5m)",
    "Closed to open (>15%) mixed broadleaved and needleleaved forest (>5m)",
    "Mosaic forest-shrubland (50-70%) / grassland (20-50%)",
    "Mosaic grassland (50-70%) / forest-shrubland (20-50%)",
    "Closed to open (>15%) shrubland (<5m)",
    "Closed to open (>15%) grassland",
    "Sparse (>15%) vegetation (woody vegetation, shrubs, grassland)",
    "Closed (>40%) broadleaved forest regularly flooded - Fresh water",
    "Closed (>40%) broadleaved semi-deciduous and/or evergreen forest regularly flooded - saline water",
    "Closed to open (>15%) vegetation (grassland, shrubland, woody vegetation) on regularly flooded or waterlogged soil - fresh, brackish or saline water",
    "Artificial surfaces and associated areas (urban areas >50%)",
    "Bare areas",
    "Water bodies",
    "Permanent snow and ice",
    "Unclassified"
  ),
  category=c(
    "cropland",
    "cropland",
    "cropland",
    "mosaic vegetation",
    "closed forest",
    "closed forest",
    "open forest",
    "closed forest",
    "open forest",
    "closed to open forest",
    "mosaic vegetation",
    "mosaic vegetation",
    "shrubland",
    "grassland",
    "sparse vegetation",
    "closed forest",
    "closed forest",
    "closed to open vegetation",
    "artificial surfaces",
    "bare areas",
    "water bodies",
    "permanent snow and ice",
    "unclassified"
  )
)

# fn to add descriptions to df
add_descriptions <- function(df) {
  df$description <- lc_descriptions$description[match(df$landcover, lc_descriptions$landcover)]
  df$category <- lc_descriptions$category[match(df$landcover, lc_descriptions$landcover)]
  return(df)
}

# loop through each df in c_values_corine list and add descriptions
for (i in 1:length(mean_c_values_esalc)) {
  mean_c_values_esalc[[i]] <- add_descriptions(mean_c_values_esalc[[i]])
}

view(mean_c_values_esalc$Bologna)

#### sistemazione dataframe per esportazione
extract_val <- function(df) {
  mean_value <- df$carbon_tonnes_per_ha[, "mean_value"]
  sem_value <- df$carbon_tonnes_per_ha[, "sem_value"]
  df_extracted <- data.frame(
    landcover=df$landcover,
    description=df$description,
    category=df$category,
    mean_value=mean_value,
    sem_value=sem_value
  )
  return(df_extracted)
}
mean_c_values_esalc <- lapply(mean_c_values_esalc, extract_val)

# modifica nome colonna da "mean_value" a "carbon_tonnes_per_ha"
mean_c_values_esalc <- lapply(mean_c_values_esalc, function(df){
  names(df)[names(df)=="mean_value"] <- "carbon_tonnes_per_ha"
  return(df)
})

##### SAVE DF as excel file ####
library("openxlsx")
write.xlsx(mean_c_values_esalc, file="/media/r_projects/sofia.prandelli2/wcmc_rail/mean_c_values_esalc.xlsx")
mean_c_values_esalc <- read.xlsx("/media/r_projects/sofia.prandelli2/wcmc_rail/mean_c_values_esalc.xlsx")

##### PLOT mean_carbon_soil_clc landcover distribution across provinces ######
# library(ggplot2)
# library(dplyr)
setwd("/media/r_projects/sofia.prandelli2/wcmc_rail/plots_c_stock_per_clc")

aggregated_data <- list()

# Loop through each df in the list
for (province_name in names(mean_carbon_soil_clc)) {
  df <- mean_carbon_soil_clc[[province_name]]
  df$province <- province_name
  aggregated_data[[province_name]] <- df
}

# Combine all df of the list into one
combined_data <- bind_rows(aggregated_data)
# get unique descriptions
unique_descriptions <- unique(combined_data$description)

for (desc in unique_descriptions) {
  # filter the combined data for the current description
  plot_data <- combined_data %>% filter(description == desc)
  if (nrow(plot_data) > 0) {
    p <- ggplot(plot_data, aes(x = province, y = mean_value)) +
      geom_point(size =0.5, color = "black") +         
      geom_line(aes(group=1), size=0.5, color = "black") +                    
      labs(title = desc, x = "Italian province", y = "Carbon stock mean value(T/ha)") +
      theme_minimal() +                              
      theme(axis.text.x = element_text(angle = 45, hjust = 1, size=4)) +
      scale_y_continuous(seq(0, max(plot_data$mean_value, na.rm = TRUE), by = 10))
    # print(p)
    ggsave(filename = paste0("c_stock_", gsub(" ", "_", desc), ".png"), plot=p, width=10, height=6)
  }
}

######## PLOT c_stock in function of lc classes for provinces ##########
setwd("C:/Users/Sofia/PhD/Analisi/c_stock/provinces_level/plots/")

category_colors <- c('Urban fabric' = 'grey', 'Industrial, commercial and transport units' ='lightgray',
                     'Mine, dump and construction sites'='darkkhaki', 'Artificial, non-agricultural vegetated areas'='lightgreen',
                     'Arable land'='gold2' , 'Permanent crops'='darkolivegreen3', 'Pastures'='palegreen3', 'Heterogeneous agricultural areas'='greenyellow','Forests'='darkgreen', 
                     'Scrub and/or herbaceous vegetation associations'='darkolivegreen2', 'Open spaces with little or no vegetation'='yellow',
                     'Inland wetlands'='darkslategray1', 'Maritime wetlands'='darkslategray2', 'Inland waters'='darkslategray3', 'Marine waters'='royalblue')

# Convert category_colors to a data frame
legend_data <- data.frame(Category = names(category_colors), Color = category_colors, stringsAsFactors = FALSE)

######## Bologna
bologna <- mean_c_val_corine[["Bologna"]]
length(unique(bologna$category))
view(bologna)

ggplot(bologna, aes(x = as.factor(landcover), y = mean_value, fill=category)) +
  geom_col() +
  labs(y ="C t/ha", x="Corine LC", title = paste("Distribution of carbon t/ha by Corine Land Cover classes - Bologna province")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  #    scale_fill_viridis_d()+ # non ha abbastanza colori per le mie classi 
  scale_fill_manual(values=category_colors, name="Macro-classes of Land Cover")+
  #  scale_fill_gradient(low="yellow", high="darkgreen") +
  #  scale_fill_gradientn(colors=terrain.colors(num_categ), name = "Values of C t/ha")
  scale_y_continuous(limits=c(0,60))
ggsave("c_stock_corine_bologna.png", width=12, height=7)

sapply(lapply(bologna, unique), length)


############# LOOP FOR ALL PROVINCES
# print max values
library(purrr)
highest_values <- map_dbl(mean_c_val_corine, ~ max(.$carbon_tonnes_per_ha))
highest_values <- as.data.frame(highest_values)
max(highest_values, na.rm=T) # 84.13283 C t/ha

plots_list <- list()

for (i in seq_along(mean_c_values_esalc)) {
  df <- mean_c_values_esalc[[i]]
  
  plot <- ggplot(df, aes(x=as.factor(landcover), y=carbon_tonnes_per_ha, fill=category)) +
    geom_col() +
    labs(x ="Corine LC", y="C t/ha", title = paste("Distribution of carbon_tonnes_per_ha by landcover -", names(mean_c_values_esalc)[i])) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    scale_fill_manual(values=category_colors, name="Macro-classes of Land Cover")+
    scale_y_continuous(limits=c(0,90))
  plots_list[[i]] <- plot
  print(plot)
  #  ggsave(paste0("c_stock_classes_", names(mean_c_values_esalc)[i], ".png"), width=12, height=7)
}


######## Plot df without Urban land cover categories ########
# Removing Urban fabrics and industrial, commercial and transport units
cat_to_filter <- c('Continuous urban fabric', 'Discontinuous urban fabric', 'Industrial or commercial units','Port areas','Airports') # Road and rail networks and associated land, 'Mineral extraction sites','Dump sites','Mine, dump and construction sites','Sport and leisure facilities', 'Green urban areas'

filt_mean_c_values_esalc <- list()

for (i in seq_along(mean_c_values_esalc)) {
  filt_mean_c_values_esalc[[i]] <- mean_c_values_esalc[[i]][!mean_c_values_esalc[[i]]$description %in% cat_to_filter, ]
}

for (i in 1:nrow(regions)) {
  names(filt_mean_c_values_esalc)[i] <- regions$name[i]
}

# Plot
setwd("C:/Users/Sofia/PhD/Analisi/c_stock/provinces_level/plots/without_urban")
plots_list <- list()

for (i in seq_along(filt_mean_c_values_esalc)) {
  df <- filt_mean_c_values_esalc[[i]]
  plot <- ggplot(df, aes(x=as.factor(landcover), y=carbon_tonnes_per_ha, fill=category)) +
    geom_col() +
    labs(x ="C t/ha", y="Corine LC", title = paste("Distribution of carbon_tonnes_per_ha by landcover -", names(mean_c_values_esalc)[i])) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    scale_fill_manual(values=category_colors, name="Macro-classes of Land Cover")+
    scale_y_continuous(limits=c(0,85))
  ggsave(paste0("c_stock_classes_", names(filt_mean_c_values_esalc)[i], ".png"), width=12, height=7)
}

export(filt_mean_c_values_esalc, "c_stock_corine_ita_without_urban.xlsx")




######## PLOT c_stock in function of ESA lc classes for provinces ##########
setwd("/media/r_projects/sofia.prandelli2/wcmc_rail/plots_c_stock_ESA_LC/")

category_colors <- c("cropland"='gold2', "mosaic vegetation"='lightgreen', "closed forest"='darkgreen', "open forest"='darkolivegreen3', "closed to open forest"='greenyellow',
                     "mosaic vegetation"="khaki","shrubland"='darkkhaki',"grassland"='darkolivegreen2',"sparse vegetation"='greenyellow',"closed to open vegetation"="green",
                     "artificial surfaces"="darkgrey","bare areas"='yellow',"water bodies"='darkslategray2',"permanent snow and ice"='darkslategray3',"unclassified"="lightgray")

# Convert category_colors to a data frame
legend_data <- data.frame(Category = names(category_colors), Color = category_colors, stringsAsFactors = FALSE)

####
category_colors2 <- c(
  "Post-flooding or irrigated croplands"="#aaefef",
  "Rainfed croplands"="#ffff63",
  "Mosaic cropland (50-70%)/ vegetation (grassland, shrubland, forest) (20-50%)"="#dcef63",
  "Mosaic vegetation (grassland, shrubland, forest) (50-70%) / cropland (20-50%)"="#cdcd64",
  "Closed to open (>15%) broadleaved evergreen and/or semi-deciduous forest (>5m)"="#006300",
  "Closed (>40%) broadleaved deciduous forest (>5m)"="#009f00",
  "Open (15-40%) broadleaved deciduous forest (>5m)"="#aac700",
  "Closed (>40%) needleleaved evergreen forest (>5m)"="#003b00",
  "Open (15-40%) needleleaved deciduous or evergreen forest (>5m)"="#286300",
  "Closed to open (>15%) mixed broadleaved and needleleaved forest (>5m)"="#788300",
  "Mosaic forest-shrubland (50-70%) / grassland (20-50%)"="#8d9f00",
  "Mosaic grassland (50-70%) / forest-shrubland (20-50%)"="#bd9500",
  "Closed to open (>15%) shrubland (<5m)"="#956300",
  "Closed to open (>15%) grassland"="#ffb431",
  "Sparse (>15%) vegetation (woody vegetation, shrubs, grassland)"="#ffebae",
  "Closed (>40%) broadleaved forest regularly flooded - Fresh water"="#00785a",
  "Closed (>40%) broadleaved semi-deciduous and/or evergreen forest regularly flooded - saline water"="#009578",
  "Closed to open (>15%) vegetation (grassland, shrubland, woody vegetation) on regularly flooded or waterlogged soil - fresh, brackish or saline water"="#00dc83",
  "Artificial surfaces and associated areas (urban areas >50%)"="#c31300",
  "Bare areas"="#fff5d6",
  "Water bodies"="#0046c7",
  "Permanent snow and ice"="#ffffff",
  "Unclassified"="#743411"
)
legend_data2 <- data.frame(Category = names(category_colors2), Color = category_colors2, stringsAsFactors = FALSE)

######## Bologna
bologna <- mean_c_values_esalc[["Bologna"]]
length(unique(bologna$category))
view(bologna)

ggplot(bologna, aes(x = as.factor(landcover), y = carbon_tonnes_per_ha, fill=category)) +
  geom_col() +
  labs(y ="C t/ha", x="Corine LC", title = paste("Distribution of carbon t/ha by ESA Land Cover classes - Bologna province")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_fill_manual(values=category_colors, name="Macro-classes of Land Cover")+
  #  scale_fill_gradient(low="yellow", high="darkgreen") +
  #  scale_fill_gradientn(colors=terrain.colors(num_categ), name = "Values of C t/ha")
  scale_y_continuous(limits=c(0,60))
ggsave("c_stock_corine_bologna.png", width=12, height=7)

sapply(lapply(bologna, unique), length)

############# LOOP FOR ALL PROVINCES
# print max values
library(purrr)
highest_values <- map_dbl(mean_c_values_esalc, ~ max(.$carbon_tonnes_per_ha))
highest_values <- as.data.frame(highest_values)
max(highest_values, na.rm=T) # 109.1171 C t/ha

plots_list <- list()

for (i in seq_along(mean_c_values_esalc)) {
  df <- mean_c_values_esalc[[i]]
  
  plot <- ggplot(df, aes(x=as.factor(landcover), y=carbon_tonnes_per_ha, fill=category)) +
    geom_col() +
    labs(x ="ESA LC", y="C t/ha", title = paste("Distribution of above and belowground biomass carbon density by landcover -", names(mean_c_values_esalc)[i])) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    scale_fill_manual(values=category_colors, name="Macro-classes of Land Cover")+
    scale_y_continuous(limits=c(0,110))
  plots_list[[i]] <- plot
  print(plot)
  ggsave(paste0("c_stock_classes_", names(mean_c_values_esalc)[i], ".png"), width=12, height=7)
}


######### Analysis of distribution of c stock values across provinces #########
combined_data <- data.frame()

for (province in names(mean_c_values_esalc)) {
  df <- mean_c_values_esalc[[province]]
  # Aggiungi colonna per nome della provincia
  df$province <- province
  # unisci dati
  combined_data <- rbind(combined_data, df)
}

# Boxplot
######### 1
ggplot(combined_data, aes(x = factor(landcover), y=carbon_tonnes_per_ha, fill=category)) +
  geom_boxplot() +
  #  facet_wrap(~ province) +
  labs(title = "Above and belowground biomass carbon density distribution per Landcover",
       subtitle="Boxplot of mean values of carbon stock per landcover per each italian province", 
       # ogni boxplot mostra la distribuzione di tutti i valori medi per ogni classe di uso del suolo per provincia. Quindi mostra la distribuzione di c stock su tutto il territorio italiano italiano
       x = "Landcover",
       y = "C T/Ha")+
  #       fill="ESA Landcover classes") +
  theme_minimal()+
  #  scale_fill_viridis_d()
  scale_fill_manual(values=category_colors, name="Macro-classes of Land Cover")
ggsave("/media/r_projects/sofia.prandelli2/wcmc_rail/boxplot_cstock_macroclasses.png", width=20, height=7,  dpi=600)

######### 2
ggplot(combined_data, aes(x = factor(landcover), y=carbon_tonnes_per_ha, fill=description)) +
  geom_boxplot() +
  labs(title = "Above and belowground biomass carbon density distribution per Landcover",
       subtitle="Boxplot of mean values of carbon stock per landcover per each italian province", 
       # ogni boxplot mostra la distribuzione di tutti i valori medi per ogni classe di uso del suolo per provincia. Quindi mostra la distribuzione di c stock su tutto il territorio italiano italiano
       x = "Landcover",
       y = "C T/Ha",
       fill="ESA Landcover classes") +
  theme_minimal()+
  scale_fill_manual(values=category_colors2, name="ESA Land Cover classes")
ggsave("/media/r_projects/sofia.prandelli2/wcmc_rail/boxplot_cstock_ESAclasses.png", width=20, height=7,  dpi=600)

######### 3
ggplot(combined_data, aes(x = factor(province), y=carbon_tonnes_per_ha, fill=province)) +
  geom_boxplot() +
  labs(title = "Above and belowground biomass carbon density distribution per Italian provinces",
       subtitle="Distribution of mean values of carbon stock per landcover per italian provinces",
       x = "Landcover",
       y = "C T/Ha",
       fill="Provinces") +
  scale_x_discrete(guide=guide_axis(angle=55), expand = c(0, 1))+
  theme_minimal()+
  theme(legend.position = "none", panel.grid=element_blank())
ggsave("/media/r_projects/sofia.prandelli2/wcmc_rail/boxplot_cstock_values_prov.png", width=22, height=7,  dpi=600)

# Violin plot 
ggplot(combined_data, aes(x = factor(landcover), y = carbon_tonnes_per_ha, fill=category)) +
  geom_violin(trim = TRUE, alpha = 0.3) + 
  #  geom_boxplot(outlier.shape = NA, width = 0.2, alpha = 0.5) + #senza outliers
  #  facet_wrap(~ province) +
  labs(title = "Above and belowground biomass carbon density distribution per Landcover",
       subtitle="Distribution of mean values of carbon stock per landcover per each italian province",
       x = "Landcover",
       y = "C T/Ha",
       fill="Landcover classes") +
  theme_minimal()+
  scale_fill_manual(values=category_colors, name="Macro-classes of Land Cover")
ggsave("/media/r_projects/sofia.prandelli2/wcmc_rail/violinplot_cstock_values_ita.png", width=12, height=7, dpi=600)



