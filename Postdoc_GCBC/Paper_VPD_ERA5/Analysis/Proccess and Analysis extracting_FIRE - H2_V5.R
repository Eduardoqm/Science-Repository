#Proccess and Analysis extracting (FIRE) - H2
#Eduardo Q Marques 24-11-2026

library(terra)
library(sf)
library(tidyverse)
library(ggpubr)
library(segmented)

#Load data ---------------------------------------------------------------------
#Driest Period length
#vpd_zone = rast("G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Rasters/Driest_Period_Nathalia/Amazon_cons_VPD_Zone.tif")
#names(vpd_zone) = "zone"
#plot(vpd_zone)

#Mapbiomas
#scf = rast("G:/My Drive/Geodata/Rasters/MapBiomes_Brazil/MB_Forest_age_2024B.tif")
#plot(scf)

#fire_freq = rast("G:/My Drive/Geodata/Rasters/MapBiomes_Brazil/Fire/MB_Fire_frequency_1985_2025.tiff")
#names(fire_freq) = "fire_freq"
#plot(fire_freq)

#f_severity = rast("G:/My Drive/Geodata/Rasters/MapBiomes_Brazil/Fire/MB_fire_severity_2024.tif")
#plot(f_severity)

#fire_scar = rast("G:/My Drive/Geodata/Rasters/MapBiomes_Brazil/Fire/MB_fire_scar_2024.tif")
#plot(fire_scar)

#fire_last = rast("G:/My Drive/Geodata/Rasters/MapBiomes_Brazil/Fire/MB_Fire_Last_year_2025.tif")
#plot(fire_last)

#fire_inter = rast("G:/My Drive/Geodata/Rasters/MapBiomes_Brazil/Fire/MB_Interval_Last_Fire_2024.tif")
#plot(fire_inter)

#Extrating values --------------------------------------------------------------
#total <- ncell(scf)
#bloco <- 1e6  #Processing by 1 million blocks

#Way to output
#caminho_saida <- "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/Dados_pixel_analises_FIRE_H2.csv"

#start.time <- Sys.time()
#first_block <- TRUE

#for (ini in seq(1, total, by = bloco)) {
#  fim <- min(ini + bloco - 1, total)
#  idx_bloco <- ini:fim

#  cat(sprintf("Pixels %.0f of %.0f to get %.0f (%.1f%%)\n",
#              ini, fim, total, 100 * fim / total))

#  val_bloco <- scf[idx_bloco][, 1]
#  validos_bloco <- !is.na(val_bloco) #To not proccess NAs

#  if (any(validos_bloco)) {
#    idx_validos <- idx_bloco[validos_bloco]
#    val_validos <- val_bloco[validos_bloco]
#    xy_bloco <- xyFromCell(scf, idx_validos)

#    df_zone <- terra::extract(vpd_zone, xy_bloco) #Extract values from zone
#    df_freq <- terra::extract(fire_freq, xy_bloco)
#    df_sev <- terra::extract(f_severity, xy_bloco)
#    df_scar <- terra::extract(fire_scar, xy_bloco)
#    df_year <- terra::extract(fire_last, xy_bloco)
#    df_inter <- terra::extract(fire_inter, xy_bloco)
#    df_bloco = cbind(df_zone, df_freq, df_sev, df_scar, df_inter, df_year)

#Include xy
#    df_bloco$age <- as.numeric(val_validos)
#    df_bloco$x   <- xy_bloco[, 1]
#    df_bloco$y   <- xy_bloco[, 2]

#Saving CSV (create first time and append after)
#    write.table(df_bloco, caminho_saida,
#                sep = ",", dec = ".",
#                row.names = FALSE,
#                col.names = first_block,
#                append = !first_block)

#    first_block <- FALSE
#  }

#Clean memory
#  rm(val_bloco, validos_bloco, xy_bloco, df_bloco)
#  if (exists("idx_validos")) rm(idx_validos, val_validos)
#  gc()
#}

#print(Sys.time() - start.time) #Proccessing in 2.28hr (Laptop)

#Analysis and graphics ---------------------------------------------------------
#df = read_csv("/home/leaf/Documentos/Paper_VPD_Marques_et_al/Dados_pixel_analises_FIRE_H2.csv") #workstation
df = read_csv("G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/Dados_pixel_analises_FIRE_H2.csv") #leptop
#df = df |> na.omit()

#colnames(df)[2:3] = c("fire_freq", "fire_last")

#Climatic Zones
#--------------------------------------------------------------
# Class |	Critery (days) | Name                               |
#--------------------------------------------------------------
# 0	    | 0–49           | Low Persistence Zone (LP)          |
# 1 	  | 50–100         | Short Persistence Zone (SP)        |
# 2     | 101–149        | Intermediate Persistence Zone (IP) |
# 3     | ≥150           | Prolonged Persistence Zone (PP)    |
#--------------------------------------------------------------
df$zone[df$zone == "0"] <- "LP"
df$zone[df$zone == "1"] <- "SP"
df$zone[df$zone == "2"] <- "IP"
df$zone[df$zone == "3"] <- "PP"

df$zone = factor(df$zone, levels = c("LP", "SP", "IP", "PP"))

#Classifying Secondary Forest age
df$age_cond = "Young"
df$age_cond[df$age > 20] <- "Old"

head(df)

#Normalyzer the frequency by the age of SF
df2 = df |> 
  filter(fire_freq < 40) |> 
  summarise(df$fire_freq = df$fire_freq/df$age)

head(df2)

#Summarize data ----------------------------------------------------------------
#All variables together
#df2 = df |> 
#  group_by(zone, age, age_cond) |> 
#  summarise(fire_freq = mean(fire_freq),
#            fire_severity = mean(fire_severity),
#            fire_scar = mean(fire_scar, na.rm = T),
#            interval_last_fire = mean(interval_last_fire))


#df3 = df2 |> 
#  pivot_longer(
#    cols = c(fire_freq, fire_severity, fire_scar, interval_last_fire),
#    names_to = "var",
#    values_to = "value") |> 
#  na.omit()

#Fire frequency
df_freq = df2 |> 
  
  group_by(zone, age, age_cond) |> 
  summarise(fire_freq = mean(fire_freq)
            n = n()) |> 
  na.omit()


#Grafics -----------------------------------------------------------------------
#Fire frequency
gg_freq_lm = ggplot(df_freq, aes(x=age, y=fire_freq, col = zone))+
  geom_point()+
  geom_smooth(se = F)+
  #stat_cor()+
  labs(x = "Age", y = "Fire Frequency (1985-2024)", col = "Zone")+
  scale_color_manual(values = c("#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  theme_bw()+
  theme(legend.position = "right"); gg_freq_lm


ggsave(gg_freq_lm,
       filename = "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/SF_Age_Fire_freq_lm_H2.png",
       dpi = 600, units = "cm", height = 11, width = 16)



#Models ------------------------------------------------------------------------
#summary(lm(age ~ fire_freq*zone, data = df))
mod_freq = lm(fire_freq ~ age*zone, data = df_freq)
summary(mod_freq)

seg_mod_freq = segmented(mod_freq, seg.Z = ~ age, by = ~zone)
summary(seg_mod_freq)





# Ajusta o modelo linear e o segmentado separadamente para cada zona
modelos_por_zona <- lapply(split(df_freq, df_freq$zone), function(dados_zona) {
  mod_lin <- lm(fire_freq ~ age, data = dados_zona)
  mod_seg <- segmented(mod_lin, seg.Z = ~ age)
  return(mod_seg)
})

# 1. Ver o resumo completo (Breakpoint e R²) de cada zona:
lapply(modelos_por_zona, summary)

# 2. Ver as inclinações exatas (antes e depois da quebra) de cada zona:
lapply(modelos_por_zona, slope)




# 2. Ajusta os modelos segmentados por zona
modelos_por_zona <- lapply(split(df_freq, df_freq$zone), function(dados_zona) {
  mod_lin <- lm(fire_freq ~ age, data = dados_zona)
  segmented(mod_lin, seg.Z = ~ age)
})

# 3. Extrai os valores ajustados (retas segmentadas) e os breakpoints
df_pred <- do.call(rbind, lapply(names(modelos_por_zona), function(z) {
  dados_z <- subset(df_freq, zone == z)
  dados_z$pred <- fitted(modelos_por_zona[[z]])
  return(dados_z)
}))

df_breaks <- do.call(rbind, lapply(names(modelos_por_zona), function(z) {
  bp <- modelos_por_zona[[z]]$psi[, "Est."]
  # Calcula o valor de Y exatamente no ponto de quebra
  y_bp <- predict(modelos_por_zona[[z]], newdata = data.frame(age = bp))
  data.frame(zone = factor(z, levels = c("LP", "SP", "IP", "PP")), 
             age = bp, 
             fire_freq = y_bp)
}))



#Fire frequency
gg_freq_seg = ggplot(df_freq, aes(x=age, y=fire_freq, col = zone))+
  geom_point(size = 1.8, alpha = 0.75)+
  geom_line(data = df_pred, aes(y = pred), linewidth = 1)+
  geom_point(data = df_breaks, aes(x = age, y = fire_freq), shape = 21, fill = "white", size = 3, stroke = 1.2, show.legend = FALSE)+
  labs(x = "Age", y = "Fire Frequency (1985-2024)", col = "Zone")+
  scale_color_manual(values = c("#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  theme_bw()+
  theme(legend.position = "right"); gg_freq_seg


ggsave(gg_freq_seg,
       filename = "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/SF_Age_Fire_freq_seg_H2.png",
       dpi = 600, units = "cm", height = 11, width = 16)














