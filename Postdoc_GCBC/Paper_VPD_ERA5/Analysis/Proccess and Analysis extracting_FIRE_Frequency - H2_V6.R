#Proccess and Analysis extracting (FIRE Frequency) - H2
#Eduardo Q Marques 01-12-2026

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

#fire_freq = rast("G:/My Drive/Geodata/Rasters/MapBiomes_Brazil/Fire/MB_Fire_Freq_by_SF_Age_2024.tif")
#names(fire_freq) = "fire_freq"
#plot(fire_freq)

#fire_freq2 = fire_freq["fire_freq" == 0] = NA
#plot(fire_freq2)
#Extrating values --------------------------------------------------------------
#total <- ncell(scf)
#bloco <- 1e6  #Processing by 1 million blocks

#Way to output
#caminho_saida <- "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/Dados_pixel_analises_FIRE_Frequency_H2.csv"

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
#    df_bloco = cbind(df_zone, df_freq)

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
library(tidyverse)
library(ggpubr)
library(segmented)

#df = read_csv("/home/leaf/Documentos/Paper_VPD_Marques_et_al/Dados_pixel_analises_FIRE_H2.csv") #workstation
df = read_csv("G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/Dados_pixel_analises_FIRE_Frequency_H2.csv") #leptop

df = df |> na.omit()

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


#Classifyng ages
df$age_class = "0-10"
df$age_class[df$age > 10] = "11-20"
df$age_class[df$age > 20] = "21-30"
df$age_class[df$age > 30] = ">30"

#Normalyzer the frequency by the age of Secondary Forest
df$fire_freq_index = df$fire_freq/df$age
head(df)

df$fire_bin = 0
df$fire_bin[df$fire_freq > 0] = 1

#Summarize data ----------------------------------------------------------------
#All Amazon
all_pixs = length(df$fire_bin)
(all_pixs*900)/1000000 #113362.7 km2 of SF in Amazon

burned_pixs =  length(df$fire_bin[df$fire_bin > 0])
(burned_pixs*900)/1000000 #19038.53 km2 (16.79%) of burned SF

#By zone?

#Fire proportion
df_all = df |> 
  group_by(age) |> 
  summarise(n = n(),
            fire_perc = (sum(fire_bin)/all_pixs)*100,
            fire_perc_pond = (sum(fire_bin)/burned_pixs)*100,
            fire_freq = mean(fire_freq),
            fire_freq_index = mean(fire_freq_index))
head(df_all)

ggplot(df_all, aes(x=age, y=fire_perc_pond))+
  geom_line(col ="gray")+
  geom_point()+
  geom_smooth(se = F)


#Fire frequency
ggplot(df_all, aes(x=age, y=fire_freq_index))+
  geom_smooth(se = F)+
  geom_point()


#Climatic Zones
df_lp = df |> filter(zone == "LP")
df_sp = df |> filter(zone == "SP")
df_ip = df |> filter(zone == "IP")
df_pp = df |> filter(zone == "PP")

df$zone_pixs = 0
df$zone_pixs[df$zone == "LP"] <- length(df_lp$x)
df$zone_pixs[df$zone == "SP"] <- length(df_sp$x)
df$zone_pixs[df$zone == "IP"] <- length(df_ip$x)
df$zone_pixs[df$zone == "PP"] <- length(df_pp$x)

df$burned_zone_pixs = 0
df$burned_zone_pixs[df$zone == "LP"] <- length(df_lp$fire_bin[df_lp$fire_bin > 0])
df$burned_zone_pixs[df$zone == "SP"] <- length(df_sp$fire_bin[df_sp$fire_bin > 0])
df$burned_zone_pixs[df$zone == "IP"] <- length(df_ip$fire_bin[df_ip$fire_bin > 0])
df$burned_zone_pixs[df$zone == "PP"] <- length(df_pp$fire_bin[df_pp$fire_bin > 0])


df_zone = df |> 
  group_by(zone, age) |> 
  summarise(n = n(),
            
            zone_pixs = mean(zone_pixs),
            burned_zone_pixs = mean(burned_zone_pixs),
            
            fire_bin_age = sum(fire_bin), #Area que queimou para a Idade

            fire_perc = (fire_bin_age/burned_pixs)*100,
            fire_perc_pond = (fire_bin_age/burned_zone_pixs)*100,
            
            fire_freq = mean(fire_freq),
            fire_freq_index = mean(fire_freq_index)) |> 
  filter(!is.na(zone))
head(df_zone)


sum(df_zone$fire_perc)
sum(df_zone$fire_perc_pond)



ggplot(df_zone, aes(x=age, y=fire_perc, col = zone))+
  geom_line()+
  geom_point()


ggplot(df_zone, aes(x=age, y=fire_freq_index, col = zone))+
  geom_point()+
  geom_smooth(se = F)
  
#stat_cor()


#Unificated Graphic ------------------------------------------------------------
df_all$zone = "All"

df_full = rbind(df_all[,c(7,1,3,4,5,6)], df_zone[,c(1,2,7,8,9,10)])

df_full$zone = factor(df_full$zone, levels = c("All", "LP", "SP", "IP", "PP"))

#write.csv(df_full, "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/Dados_summarised_FIRE_Perc_Freq_H2.csv", row.names = F)


gg_perc = ggplot(df_full, aes(x=age, y=fire_perc_pond, col = zone))+
  geom_line(alpha = 0.7)+
  geom_point(alpha = 0.7)+
  #geom_smooth(se = F)+
  labs(x = "Age", y = "Burned Secondary Forest (%)", col = NULL)+
  scale_color_manual(values = c("black", "#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  scale_x_continuous(breaks = seq(1, 39, by = 2),
                     expand = expansion(add = c(0.5, 0.5)))+
  theme_classic2()+
  theme(legend.position = "top"); gg_perc


ggsave(gg_perc,
       filename = "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/SF_Age_Fire_perc_H2.png",
       dpi = 600, units = "cm", height = 11, width = 16)


#Fire frequency
gg_freq_lm = ggplot(df_full, aes(x=age, y=fire_freq_index, col = zone))+
  geom_smooth(se = F, alpha = 0.7)+
  geom_point(alpha = 0.7)+
  #stat_cor()+
  labs(x = "Age", y = "Fire Frequency Index", col = NULL)+
  scale_color_manual(values = c("black", "#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  scale_x_continuous(breaks = seq(1, 39, by = 2),
                     expand = expansion(add = c(0.5, 0.5)))+
  theme_classic2()+
  theme(legend.position = "top"); gg_freq_lm


ggsave(gg_freq_lm,
       filename = "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/SF_Age_Fire_freq_lm_H2.png",
       dpi = 600, units = "cm", height = 11, width = 16)


#Models ------------------------------------------------------------------------
#summary(lm(age ~ fire_freq_index*zone, data = df))
mod_freq = lm(fire_freq_index ~ age*zone, data = df_full)
summary(mod_freq)

#Segmentar


########
#Results

(burned_pixs/all_pixs)*100 #16.79435
#Aproximadamente 16,8% das SFs já sofreram algum incendio ao longo de sua existencia.


(unique(df_zone$burned_zone_pixs)/unique(df_zone$zone_pixs))*100
#LP 3.794057
#SP 11.238560
#IP 21.917452
#PP 20.120987

#Olhando pelas zonas 3,8% das SFs na LP, 11,2% da SP, 22% da IP e 20% da PP já sofreram incencio em algum momento.



#Difference by Control (LP) ----------------------------------------------------
lp_perc <- df_full |> 
  group_by(age, zone) |> 
  filter(zone == "LP") |> 
  summarize(fire_perc_pond_lp = fire_perc_pond)

df_delta_perc <- df_full |> 
  filter(zone != "LP") |>
  left_join(lp_perc, by = "age") |> 
  mutate(delta = fire_perc_pond - fire_perc_pond_lp)



pd <- position_dodge(width = 0.6)

ggplot(df_delta_perc, aes(x = age, y = delta, col = zone.x)) +
  geom_line()+
  geom_point(size = 1) +
  #geom_col(position = pd)+
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  labs(x = "Age", 
       y = "Delta Burned Secondary Forest from LP", 
       col = NULL) +
  scale_color_manual(values = c("All" = "black", 
                               "SP" = "#fdbf6f", 
                               "IP" = "#ff7700", 
                               "PP" = "#dc1010")) +
  facet_wrap(~zone.x)+
  theme_classic2() +
  theme(legend.position = "top")



lp_freq <- df_full |> 
  group_by(age, zone) |> 
  filter(zone == "LP") |> 
  summarize(fire_freq_index_lp = fire_freq_index)

df_delta_freq <- df_full |> 
  filter(zone != "LP") |>
  left_join(lp_freq, by = "age") |> 
  mutate(delta = fire_freq_index - fire_freq_index_lp)


ggplot(df_delta_freq, aes(x = age, y = delta, col = zone.x)) +
  geom_line()+
  geom_point(size = 1) +
  #geom_col(position = pd)+
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  labs(x = "Age", 
       y = "Delta Fire Frequency Index from LP", 
       col = NULL) +
  scale_color_manual(values = c("All" = "black", 
                               "SP" = "#fdbf6f", 
                               "IP" = "#ff7700", 
                               "PP" = "#dc1010")) +
  theme_classic2() +
  theme(legend.position = "top")


#Difference by Control (Full Amazon) -------------------------------------------
all_perc <- df_full |> 
  group_by(age, zone) |> 
  filter(zone == "All") |> 
  summarize(fire_perc_pond_all = fire_perc_pond)

df_delta_perc <- df_full |> 
  filter(zone != "All") |>
  left_join(all_perc, by = "age") |> 
  mutate(delta = fire_perc_pond - fire_perc_pond_all)


ggplot(df_delta_perc, aes(x = age, y = delta, col = zone.x)) +
  geom_line()+
  geom_point(size = 1) +
  #geom_col(position = pd)+
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  labs(x = "Age", 
       y = "Delta Burned Secondary Forest from LP", 
       col = NULL) +
  scale_color_manual(values = c("LP" = "#ffe101", 
                               "SP" = "#fdbf6f", 
                               "IP" = "#ff7700", 
                               "PP" = "#dc1010")) +
  theme_classic2() +
  theme(legend.position = "top")



all_freq <- df_full |> 
  group_by(age, zone) |> 
  filter(zone == "All") |> 
  summarize(fire_freq_index_all = fire_freq_index)

df_delta_freq <- df_full |> 
  filter(zone != "All") |>
  left_join(all_freq, by = "age") |> 
  mutate(delta = fire_freq_index - fire_freq_index_all)


ggplot(df_delta_freq, aes(x = age, y = delta, col = zone.x)) +
  geom_line()+
  geom_point(size = 1) +
  #geom_col(position = pd)+
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  labs(x = "Age", 
       y = "Delta Fire Frequency Index from LP", 
       col = NULL) +
  scale_color_manual(values = c("LP" = "#ffe101", 
                               "SP" = "#fdbf6f", 
                               "IP" = "#ff7700", 
                               "PP" = "#dc1010")) +
  theme_classic2() +
  theme(legend.position = "top")





################################################################################

#-------------------------------------------------------------------------------

#Age classes -------------------------------------------------------------------
#Fire proportion
df_all = df |> 
  group_by(age, age_class) |> 
  summarise(n = n(),
            fire_perc = (sum(fire_bin)/all_pixs)*100,
            fire_perc_pond = (sum(fire_bin)/burned_pixs)*100,
            fire_freq = mean(fire_freq),
            fire_freq_index = mean(fire_freq_index))
head(df_all)

df_all_class <- df_all |> 
  group_by(age_class) |> 
  summarise(
    sd_perc = sd(fire_perc_pond),
    se_perc = sd_perc / sqrt(n()),
    ic_low_perc = mean(fire_perc_pond) - qt(0.95, df = n()-1) * se_perc,
    ic_up_perc = mean(fire_perc_pond) + qt(0.95, df = n()-1) * se_perc,
    fire_perc_pond = mean(fire_perc_pond),
    
    sd_freq = sd(fire_freq_index),
    se_freq = sd_freq / sqrt(n()),
    ic_low_freq = mean(fire_freq_index) - qt(0.95, df = n()-1) * se_freq,
    ic_up_freq = mean(fire_freq_index) + qt(0.95, df = n()-1) * se_freq,
    fire_freq_index = mean(fire_freq_index))


ggplot(df_all_class, aes(x=age_class, y=fire_perc_pond))+
  geom_errorbar(aes(ymin = ic_low_perc, ymax = ic_up_perc), width = 0.2)+
  geom_point()
  
#Fire frequency
ggplot(df_all_class, aes(x=age_class, y=fire_freq_index))+
  geom_errorbar(aes(ymin = ic_low_freq, ymax = ic_up_freq), width = 0.2)+
  geom_point()


#Climatic Zones ----------------------------------------------------------------
df_lp = df |> filter(zone == "LP")
df_sp = df |> filter(zone == "SP")
df_ip = df |> filter(zone == "IP")
df_pp = df |> filter(zone == "PP")

df$zone_pixs = 0
df$zone_pixs[df$zone == "LP"] <- length(df_lp$x)
df$zone_pixs[df$zone == "SP"] <- length(df_sp$x)
df$zone_pixs[df$zone == "IP"] <- length(df_ip$x)
df$zone_pixs[df$zone == "PP"] <- length(df_pp$x)

df$burned_zone_pixs = 0
df$burned_zone_pixs[df$zone == "LP"] <- length(df_lp$fire_bin[df_lp$fire_bin > 0])
df$burned_zone_pixs[df$zone == "SP"] <- length(df_sp$fire_bin[df_sp$fire_bin > 0])
df$burned_zone_pixs[df$zone == "IP"] <- length(df_ip$fire_bin[df_ip$fire_bin > 0])
df$burned_zone_pixs[df$zone == "PP"] <- length(df_pp$fire_bin[df_pp$fire_bin > 0])

df_zone = df |> 
  group_by(zone, age, age_class) |> 
  summarise(n = n(),
            
            zone_pixs = mean(zone_pixs),
            burned_zone_pixs = mean(burned_zone_pixs),
            
            fire_bin = sum(fire_bin),
            
            fire_perc = (fire_bin/burned_pixs)*100,
            fire_perc_pond = (fire_bin/burned_zone_pixs)*100,
            
            fire_freq = mean(fire_freq),
            fire_freq_index = mean(fire_freq_index)) |> 
  filter(!is.na(zone))
head(df_zone)


sum(df_zone$fire_perc)
sum(df_zone$fire_perc_pond)



df_zone_class = df_zone |> 
  group_by(age_class, zone) |> 
  summarise(
    sd_perc = sd(fire_perc),
    se_perc = sd_perc / sqrt(n()),
    ic_low_perc = mean(fire_perc) - qt(0.95, df = n()-1) * se_perc,
    ic_up_perc = mean(fire_perc) + qt(0.95, df = n()-1) * se_perc,
    fire_perc = mean(fire_perc),
    
    sd_freq = sd(fire_freq_index),
    se_freq = sd_freq / sqrt(n()),
    ic_low_freq = mean(fire_freq_index) - qt(0.95, df = n()-1) * se_freq,
    ic_up_freq = mean(fire_freq_index) + qt(0.95, df = n()-1) * se_freq,
    fire_freq_index = mean(fire_freq_index))
  
df_zone_class$age_class = factor(df_zone_class$age_class, levels = c("0-10", "11-20", "21-30", ">30"))

ggplot(df_zone_class, aes(x=age_class, y=fire_perc, col = zone))+
  geom_errorbar(aes(ymin = ic_low_perc, ymax = ic_up_perc), width = 0.2)+
  geom_point()


ggplot(df_zone_class, aes(x=age_class, y=fire_freq_index, col = zone))+
  geom_errorbar(aes(ymin = ic_low_freq, ymax = ic_up_freq), width = 0.2)+
  geom_point()



#Unificated Graphic ------------------------------------------------------------
df_all_class$zone = "All"

df_full_class = rbind(df_all_class, df_zone_class)

df_full_class$zone = factor(df_full_class$zone, levels = c("All", "LP", "SP", "IP", "PP"))
df_full_class$age_class = factor(df_full_class$age_class, levels = c("0-10", "11-20", "21-30", ">30"))

#write.csv(df_full, "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/Dados_summarised_FIRE_Perc_Freq_H2.csv", row.names = F)

pd <- position_dodge(width = 0.6)

gg_perc = ggplot(df_full_class, aes(x=age_class, y=fire_perc, col = zone))+
  geom_errorbar(aes(ymin = ic_low_perc, ymax = ic_up_perc), width = 0.2, position = pd)+
  geom_point(position = pd)+
  labs(x = "Age", y = "Burned Secondary Forest (%)", col = NULL)+
  scale_color_manual(values = c("black", "#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  theme_classic2()+
  theme(legend.position = "top"); gg_perc


ggsave(gg_perc,
       filename = "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/SF_AgeClass_Fire_perc_H2.png",
       dpi = 600, units = "cm", height = 11, width = 16)



#Fire frequency
gg_freq_lm = ggplot(df_full_class, aes(x=age_class, y=fire_freq_index, col = zone))+
  geom_errorbar(aes(ymin = ic_low_freq, ymax = ic_up_freq), width = 0.2, position = pd)+
  geom_point(position = pd)+
  labs(x = "Age", y = "Fire Frequency Index", col = NULL)+
  scale_color_manual(values = c("black", "#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  theme_classic2()+
  theme(legend.position = "top"); gg_freq_lm


ggsave(gg_freq_lm,
       filename = "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/SF_AgeClass_Fire_freq_lm_H2.png",
       dpi = 600, units = "cm", height = 11, width = 16)


#Difference by Control (LP) ----------------------------------------------------
lp_perc <- df_full_class |> 
  group_by(age_class, zone) |> 
  filter(zone == "LP") |> 
  summarize(fire_perc_pond_lp = fire_perc_pond)

df_delta_perc <- df_full_class |> 
  filter(zone != "LP") |>
  left_join(lp_perc, by = "age_class") |> 
  mutate(delta = fire_perc_pond - fire_perc_pond_lp)


ggplot(df_delta_perc, aes(x = age_class, y = delta, fill = zone.x)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  #geom_point(position = pd, size = 3) +
  geom_col(position = pd)+
  labs(x = "Age", 
       y = "Delta Burned Secondary Forest from LP", 
       fill = "Zone") +
  scale_fill_manual(values = c("All" = "black", 
                                "SP" = "#fdbf6f", 
                                "IP" = "#ff7700", 
                                "PP" = "#dc1010")) +
  theme_classic2() +
  theme(legend.position = "top")



lp_freq <- df_full_class |> 
  group_by(age_class, zone) |> 
  filter(zone == "LP") |> 
  summarize(fire_freq_index_lp = fire_freq_index)

df_delta_freq <- df_full_class |> 
  filter(zone != "LP") |>
  left_join(lp_freq, by = "age_class") |> 
  mutate(delta = fire_freq_index - fire_freq_index_lp)


ggplot(df_delta_freq, aes(x = age_class, y = delta, fill = zone.x)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  #geom_point(position = pd, size = 3) +
  geom_col(position = pd)+
  labs(x = "Age", 
       y = "Delta Fire Frequency Index from LP", 
       fill = "Zone") +
  scale_fill_manual(values = c("All" = "black", 
                               "SP" = "#fdbf6f", 
                               "IP" = "#ff7700", 
                               "PP" = "#dc1010")) +
  theme_classic2() +
  theme(legend.position = "top")


#Difference by Control (Full Amazon) -------------------------------------------
all_perc <- df_full_class |> 
  group_by(age_class, zone) |> 
  filter(zone == "All") |> 
  summarize(fire_perc_pond_all = fire_perc_pond)

df_delta_perc <- df_full_class |> 
  filter(zone != "All") |>
  left_join(all_perc, by = "age_class") |> 
  mutate(delta = fire_perc_pond - fire_perc_pond_all)


ggplot(df_delta_perc, aes(x = age_class, y = delta, fill = zone.x)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  #geom_point(position = pd, size = 3) +
  geom_col(position = pd)+
  labs(x = "Age", 
       y = "Delta Burned Secondary Forest from full Amazon", 
       fill = "Zone") +
  scale_fill_manual(values = c("LP" = "#ffe101", 
                               "SP" = "#fdbf6f", 
                               "IP" = "#ff7700", 
                               "PP" = "#dc1010")) +
  theme_classic2() +
  theme(legend.position = "top")



all_freq <- df_full_class |> 
  group_by(age_class, zone) |> 
  filter(zone == "All") |> 
  summarize(fire_freq_index_all = fire_freq_index)

df_delta_freq <- df_full_class |> 
  filter(zone != "All") |>
  left_join(all_freq, by = "age_class") |> 
  mutate(delta = fire_freq_index - fire_freq_index_all)


ggplot(df_delta_freq, aes(x = age_class, y = delta, fill = zone.x)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  #geom_point(position = pd, size = 3) +
  geom_col(position = pd)+
  labs(x = "Age", 
       y = "Delta Fire Frequency Index from full Amazon", 
       fill = "Zone") +
  scale_fill_manual(values = c("LP" = "#ffe101", 
                               "SP" = "#fdbf6f", 
                               "IP" = "#ff7700", 
                               "PP" = "#dc1010")) +
  theme_classic2() +
  theme(legend.position = "top")







