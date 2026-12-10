#Proccess and Analysis extracting (FIRE percentage and Frequency) - H2
#Eduardo Q Marques 09-12-2026

library(tidyverse)
library(ggpubr)
library(segmented)

#Configs
pd <- position_dodge(width = 0.6)

#Load data Secondary Forest pixels by pixel ------------------------------------
#df = read_csv("/home/leaf/Documentos/Paper_VPD_Marques_et_al/Dados_pixel_analises_FIRE_H2.csv") #workstation
df = read_csv("G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/Dados_pixel_analises_FIRE_Frequency_H2.csv") #leptop

df = df |> na.omit()

#Climatic Zones
#-------------------------------------------------------------------
# Class |	Critery (days) | Name                                    |
#-------------------------------------------------------------------
# 0	    | 0–49           | Low Flammability Risk Zone (LFR)         |
# 1 	  | 50–100         | Short Flammability Risk Zone (SFR)       |
# 2     | 101–149        | Intermediate Flammability Risk Zone (IFR)|
# 3     | ≥150           | High Flammability Risk Zone (HFR)        |
#-------------------------------------------------------------------
df$zone[df$zone == "0"] <- "LFR"
df$zone[df$zone == "1"] <- "SFR"
df$zone[df$zone == "2"] <- "IFR"
df$zone[df$zone == "3"] <- "HFR"

df$zone = factor(df$zone, levels = c("LFR", "SFR", "IFR", "HFR"))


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

#General Summarized data -------------------------------------------------------
#All Amazon
all_pixs = length(df$fire_bin); all_pixs
(all_pixs*900)/1000000 #113362.7 km2 of SF in Amazon

burned_pixs =  length(df$fire_bin[df$fire_bin > 0])
(burned_pixs*900)/1000000 #19038.53 km2 (16.79%) of burned SF


#From a total of 113362.7 km2 of SF in Amazon, 19038.53 km2 (16.79%) of burned in they existence.


#By zone?



#Fire proportion ---------------------------------------------------------------
#All Amazon
fire_amazon = df |> 
  group_by(age, age_class) |> 
  summarise(n = n(),
            fire_perc = (sum(fire_bin)/all_pixs)*100,
            fire_area_km2 = (sum(fire_bin)*900)/1000000) #Area of burned pixel by age/all Secondary pixels

head(fire_amazon)
sum(fire_amazon$fire_perc)
sum(fire_amazon$fire_area_km2)
fire_amazon$age_class = factor(fire_amazon$age_class, levels = c("0-10", "11-20", "21-30", ">30"))

ggplot(fire_amazon, aes(x=age, y=fire_area_km2))+
  geom_col()

ggplot(fire_amazon, aes(x=age_class, y=fire_area_km2))+
  stat_summary(fun = sum, geom = "col", position = pd)

ggplot(fire_amazon, aes(x=age, y=fire_perc))+
  geom_line()

ggplot(fire_amazon, aes(x=age_class, y=fire_perc))+
  stat_summary(fun = mean, geom = "point", position = pd)+
  stat_summary(fun.data = mean_cl_boot, geom = "errorbar", position = pd, width = 0.2)

#Climatic Zones
fire_zone = df |> 
  group_by(zone, age, age_class) |> 
  summarise(n = n(),
            fire_perc = (sum(fire_bin)/burned_pixs)*100,
            fire_area_km2 = (sum(fire_bin)*900)/1000000) |> #Area of burned pixel by age and zone/all Secondary pixels
  filter(!is.na(zone))

head(fire_zone)
sum(fire_zone$fire_perc)
sum(fire_zone$fire_area_km2)
fire_zone$age_class = factor(fire_zone$age_class, levels = c("0-10", "11-20", "21-30", ">30"))

ggplot(fire_zone, aes(x=age, y=fire_area_km2, fill = zone))+
  geom_col(position = pd)

ggplot(fire_zone, aes(x=age_class, y=fire_area_km2, fill = zone))+
  stat_summary(fun = sum, geom = "col", position = pd)

ggplot(fire_zone, aes(x=age, y=fire_perc, col = zone))+
  geom_line()

ggplot(fire_zone, aes(x=age_class, y=fire_perc, col = zone))+
  stat_summary(fun = mean, geom = "point", position = pd)+
  stat_summary(fun.data = mean_cl_boot, geom = "errorbar", position = pd, width = 0.2)


#Unificated Graphic
fire_amazon$zone = "Amazon"
fire_full = rbind(fire_amazon, fire_zone)

head(fire_full)
fire_full$zone = factor(fire_full$zone, levels = c("Amazon", "LFR", "SFR", "IFR", "HFR"))

write.csv(fire_full, "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/Dados_summarised_FIRE_Perc_H2.csv", row.names = F)


gg_perc = ggplot(fire_full, aes(x=age, y=fire_perc, col = zone))+
  geom_line(alpha = 0.7)+
  geom_point(alpha = 0.7)+
  #geom_smooth(se = F)+
  labs(title = "a)", x = "Age", y = "Burned Secondary Forest (%)", col = NULL)+
  scale_color_manual(values = c("black", "#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  scale_x_continuous(breaks = seq(1, 39, by = 2),
                     expand = expansion(add = c(0.5, 0.5)))+
  theme_classic2()+
  theme(legend.position = "top"); gg_perc


gg_perc_class = ggplot(fire_full, aes(x=age_class, y=fire_perc, col = zone))+
  stat_summary(fun = mean, geom = "point", position = pd)+
  stat_summary(fun.data = mean_cl_boot, geom = "errorbar", position = pd, width = 0.2)+
  labs(title = "b)", x = "Age", y = "Burned Secondary Forest (%)", col = NULL)+
  scale_color_manual(values = c("black", "#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  theme_classic2()+
  theme(legend.position = "top"); gg_perc_class


gg_perc_all = ggarrange(gg_perc, gg_perc_class,
                        ncol = 1, common.legend = T); gg_perc_all

ggsave(gg_perc_all,
       filename = "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/SF_AgeAll_Fire_perc_H2.png",
       dpi = 600, units = "cm", height = 22, width = 16, bg = "white")



#Fire frequency ----------------------------------------------------------------
#All Amazon
freq_amazon = df |> 
  group_by(age, age_class) |> 
  summarise(n = n(),
            fire_freq_index = mean(fire_freq_index))

head(freq_amazon)
freq_amazon$age_class = factor(freq_amazon$age_class, levels = c("0-10", "11-20", "21-30", ">30"))

ggplot(freq_amazon, aes(x=age, y=fire_freq_index))+
  geom_point()+
  geom_smooth()

ggplot(freq_amazon, aes(x=age_class, y=fire_freq_index))+
  stat_summary(fun = mean, geom = "point", position = pd)+
  stat_summary(fun.data = mean_cl_boot, geom = "errorbar", width = 0.2)


#Climatic Zones
freq_zone = df |> 
  group_by(zone, age, age_class) |> 
  summarise(n = n(),
            fire_freq_index = mean(fire_freq_index)) |>
  filter(!is.na(zone))

head(freq_zone)
freq_zone$age_class = factor(freq_zone$age_class, levels = c("0-10", "11-20", "21-30", ">30"))

ggplot(freq_zone, aes(x=age, y=fire_freq_index, col = zone))+
  geom_point()+
  geom_smooth()

ggplot(freq_zone, aes(x=age_class, y=fire_freq_index, col = zone))+
  stat_summary(fun = mean, geom = "point", position = pd)+
  stat_summary(fun.data = mean_cl_boot, geom = "errorbar", position = pd, width = 0.2)


#Unificated Graphic
freq_amazon$zone = "Amazon"
freq_full = rbind(freq_amazon, freq_zone)

head(freq_full)
freq_full$zone = factor(freq_full$zone, levels = c("Amazon", "LFR", "SFR", "IFR", "HFR"))

write.csv(freq_full, "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/Dados_summarised_FIRE_Frequency_H2.csv", row.names = F)


gg_freq = ggplot(freq_full, aes(x=age, y=fire_freq_index, col = zone))+
  geom_point(alpha = 0.7)+
  geom_smooth(se = F)+
  labs(title = "a)", x = "Age", y = "Fire Frequency Index", col = NULL)+
  scale_color_manual(values = c("black", "#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  scale_x_continuous(breaks = seq(1, 39, by = 2),
                     expand = expansion(add = c(0.5, 0.5)))+
  theme_classic2()+
  theme(legend.position = "top"); gg_freq


gg_freq_class = ggplot(freq_full, aes(x=age_class, y=fire_freq_index, col = zone))+
  stat_summary(fun = mean, geom = "point", position = pd)+
  stat_summary(fun.data = mean_cl_boot, geom = "errorbar", position = pd, width = 0.2)+
  labs(title = "b)", x = "Age", y = "Fire Frequency Index", col = NULL)+
  scale_color_manual(values = c("black", "#ffe101", "#fdbf6f", "#ff7700", "#dc1010"))+
  theme_classic2()+
  theme(legend.position = "top"); gg_freq_class


gg_freq_all = ggarrange(gg_freq, gg_freq_class,
                        ncol = 1, common.legend = T); gg_freq_all

ggsave(gg_freq_all,
       filename = "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/SF_AgeAll_Fire_freq_H2.png",
       dpi = 600, units = "cm", height = 22, width = 16, bg = "white")


#Segmented regression ----------------------------------------------------------

zonas <- c("Amazon", "LFR", "SFR", "IFR", "HFR")

walk(zonas, function(z) {
  df_z <- filter(freq_full, zone == z)
  m_lm <- lm(fire_freq_index ~ age, data = df_z)
  m_seg <- segmented(m_lm, seg.Z = ~age)
  
  cat("\n========================================\n")
  cat("ZONA:", z, "\n")
  cat("========================================\n")
  print(summary(m_seg))
  print(slope(m_seg))
})


#Graph

# 1. Ajustar modelo segmentado por zona e gerar predições e breakpoints
zonas <- unique(freq_full$zone)

modelos_seg <- map(zonas, function(z) {
  df_z <- filter(freq_full, zone == z)
  m_lm <- lm(fire_freq_index ~ age, data = df_z)
  segmented(m_lm, seg.Z = ~age) # ajusta 1 breakpoint automaticamente
}) %>% set_names(zonas)

# Tabela com valores preditos (predict) ao longo da idade
pred_seg <- map_dfr(zonas, function(z) {
  df_z <- filter(freq_full, zone == z)
  tibble(
    zone = z,
    age = df_z$age,
    pred = predict(modelos_seg[[z]])
  )
})

# Tabela com os breakpoints estimados
breaks_seg <- map_dfr(zonas, function(z) {
  psi_mat <- modelos_seg[[z]]$psi
  tibble(
    zone = z,
    bp = if (!is.null(psi_mat)) psi_mat[, "Est."] else NA_real_
  )
})

# Conferir inclinações (slopes) e breakpoints de cada zona
walk(zonas, function(z) {
  cat("\n=== Zona:", z, "===\n")
  print(summary(modelos_seg[[z]]))
  print(slope(modelos_seg[[z]]))
})

# 2. Gráfico com pontos observados + linhas preditas do modelo segmentado
gg_freq_seg <- ggplot(freq_full, aes(x = age, y = fire_freq_index, col = zone)) +
  geom_point(alpha = 0.7) +
  geom_line(data = pred_seg, aes(x = age, y = pred, col = zone), linewidth = 1) +
  geom_vline(data = breaks_seg, aes(xintercept = bp, col = zone),
             linetype = "dashed", linewidth = 0.7, alpha = 0.8) +
  labs(title = "a)", x = "Age", y = "Fire Frequency Index", col = NULL) +
  scale_color_manual(values = c(
    "Amazon" = "black",
    "LFR"    = "#ffe101",
    "SFR"    = "#fdbf6f",
    "IFR"    = "#ff7700",
    "HFR"    = "#dc1010"
  )) +
  scale_x_continuous(breaks = seq(1, 39, by = 2),
                     expand = expansion(add = c(0.5, 0.5))) +
  theme_classic2() +
  theme(legend.position = "top"); gg_freq_seg





gg_freq_all = ggarrange(gg_freq_seg, gg_freq_class,
                        ncol = 1, common.legend = T); gg_freq_all

ggsave(gg_freq_all,
       filename = "G:/My Drive/Research/PosDoc_GCBC/Dados e Analises/Paper1_VPD_ERA5/H2/SF_AgeAll_Fire_freq_H2.png",
       dpi = 600, units = "cm", height = 22, width = 16, bg = "white")













#Difference by Control (LP) ----------------------------------------------------
lp_perc <- df_full |> 
  group_by(age, zone) |> 
  filter(zone == "LFR") |> 
  summarize(fire_perc_pond_lp = fire_perc_pond)

df_delta_perc <- df_full |> 
  filter(zone != "LFR") |>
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
                                "SFR" = "#fdbf6f", 
                                "IFR" = "#ff7700", 
                                "HFR" = "#dc1010")) +
  facet_wrap(~zone.x)+
  theme_classic2() +
  theme(legend.position = "top")



lp_freq <- df_full |> 
  group_by(age, zone) |> 
  filter(zone == "LFR") |> 
  summarize(fire_freq_index_lp = fire_freq_index)

df_delta_freq <- df_full |> 
  filter(zone != "LFR") |>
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
                                "SFR" = "#fdbf6f", 
                                "IFR" = "#ff7700", 
                                "HFR" = "#dc1010")) +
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
  scale_color_manual(values = c("LFR" = "#ffe101", 
                                "SFR" = "#fdbf6f", 
                                "IFR" = "#ff7700", 
                                "HFR" = "#dc1010")) +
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
  scale_color_manual(values = c("LFR" = "#ffe101", 
                                "SFR" = "#fdbf6f", 
                                "IFR" = "#ff7700", 
                                "HFR" = "#dc1010")) +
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
df_lp = df |> filter(zone == "LFR")
df_sp = df |> filter(zone == "SFR")
df_ip = df |> filter(zone == "IFR")
df_pp = df |> filter(zone == "HFR")

df$zone_pixs = 0
df$zone_pixs[df$zone == "LFR"] <- length(df_lp$x)
df$zone_pixs[df$zone == "SFR"] <- length(df_sp$x)
df$zone_pixs[df$zone == "IFR"] <- length(df_ip$x)
df$zone_pixs[df$zone == "HFR"] <- length(df_pp$x)

df$burned_zone_pixs = 0
df$burned_zone_pixs[df$zone == "LFR"] <- length(df_lp$fire_bin[df_lp$fire_bin > 0])
df$burned_zone_pixs[df$zone == "SFR"] <- length(df_sp$fire_bin[df_sp$fire_bin > 0])
df$burned_zone_pixs[df$zone == "IFR"] <- length(df_ip$fire_bin[df_ip$fire_bin > 0])
df$burned_zone_pixs[df$zone == "HFR"] <- length(df_pp$fire_bin[df_pp$fire_bin > 0])

fire_zone = df |> 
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
head(fire_zone)


sum(fire_zone$fire_perc)
sum(fire_zone$fire_perc_pond)



fire_zone_class = fire_zone |> 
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

fire_zone_class$age_class = factor(fire_zone_class$age_class, levels = c("0-10", "11-20", "21-30", ">30"))

ggplot(fire_zone_class, aes(x=age_class, y=fire_perc, col = zone))+
  geom_errorbar(aes(ymin = ic_low_perc, ymax = ic_up_perc), width = 0.2)+
  geom_point()


ggplot(fire_zone_class, aes(x=age_class, y=fire_freq_index, col = zone))+
  geom_errorbar(aes(ymin = ic_low_freq, ymax = ic_up_freq), width = 0.2)+
  geom_point()



#Unificated Graphic ------------------------------------------------------------
df_all_class$zone = "All"

df_full_class = rbind(df_all_class, fire_zone_class)

df_full_class$zone = factor(df_full_class$zone, levels = c("All", "LFR", "SFR", "IFR", "HFR"))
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
  filter(zone == "LFR") |> 
  summarize(fire_perc_pond_lp = fire_perc_pond)

df_delta_perc <- df_full_class |> 
  filter(zone != "LFR") |>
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
                               "SFR" = "#fdbf6f", 
                               "IFR" = "#ff7700", 
                               "HFR" = "#dc1010")) +
  theme_classic2() +
  theme(legend.position = "top")



lp_freq <- df_full_class |> 
  group_by(age_class, zone) |> 
  filter(zone == "LFR") |> 
  summarize(fire_freq_index_lp = fire_freq_index)

df_delta_freq <- df_full_class |> 
  filter(zone != "LFR") |>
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
                               "SFR" = "#fdbf6f", 
                               "IFR" = "#ff7700", 
                               "HFR" = "#dc1010")) +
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
  scale_fill_manual(values = c("LFR" = "#ffe101", 
                               "SFR" = "#fdbf6f", 
                               "IFR" = "#ff7700", 
                               "HFR" = "#dc1010")) +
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
  scale_fill_manual(values = c("LFR" = "#ffe101", 
                               "SFR" = "#fdbf6f", 
                               "IFR" = "#ff7700", 
                               "HFR" = "#dc1010")) +
  theme_classic2() +
  theme(legend.position = "top")







