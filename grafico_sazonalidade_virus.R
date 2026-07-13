library(tidyr)
library(dplyr)
library(tidyverse)
library(vroom)
library(mem)
library(readxl)
library(zoo)
library(Hmisc)
library(geobr)
require(geofacet)
library(tmap)
library(rio)
library(ggthemes)
library(patchwork)
###Pop

path = "https://raw.githubusercontent.com/infogripe/Boletim_InfoGripe/main/Dados/InfoGripe/casos_semanais_fx_etaria_virus_sem_filtro_febre.csv"
dados <- read.csv2(file = path)

flu<- dados %>%
  filter(epiyear %in% c(2019, 2023, 2024), DS_UF_SIGLA=="BR", fx_etaria=="Total") %>%
  select(DS_UF_SIGLA,Ano.epidemiológico, Semana.epidemiológica, FLU_A, VSR)%>%
  pivot_longer(FLU_A:VSR, values_to = "cases", names_to = "virus") 

covi<- dados %>%
  filter(epiyear %in% c( 2023, 2024, 2025), DS_UF_SIGLA=="BR", fx_etaria=="Total") %>%
  select(DS_UF_SIGLA,Ano.epidemiológico, Semana.epidemiológica, SARS2)%>%
  pivot_longer(SARS2, values_to = "cases", names_to = "virus") %>%
  bind_rows(flu) %>%
  dplyr::mutate(virus2=case_when( 
    virus=="FLU_A"~"Influenza A",
    virus=="VSR" ~ "VSR",
    virus=="SARS2" ~ "SARS-CoV-2"
  ) )

covi$virus2 <- factor(covi$virus2, 
                           levels = c("Influenza A",
                                      "VSR",
                                      "SARS-CoV-2"))

tiff("plot_BR_SAZO.tiff", units="cm", width=30, height=10, res=300)

ggplot(covi, aes(x=Semana.epidemiológica, y=cases, colour=as.factor(Ano.epidemiológico)))+
geom_line(linewidth = 0.8)+
  facet_wrap(~virus2, scale="free")+
  scale_color_manual(values=colorblind_pal()(8)[c(4, 3, 2, 6)])+
  labs(
    x = "Semana epidemiológica",
    y = 'Casos de SRAG', 
    color = '', 
    fill = ''
  ) +
  theme_bw()+
  theme(axis.text = element_text(size=10),
        axis.title = element_text(size=11),
        strip.background=element_rect(colour = "#f0f0f0", fill = "#f0f0f0"),
        strip.text = element_text(face = "bold", size=12))

dev.off()



library(dplyr)
library(ggplot2)

# Dados
srag <- dados %>%
  filter(
    epiyear >= 2016,
    epiyear <= 2025,
    !epiyear %in% c(2020, 2021, 2022),
    DS_UF_SIGLA == "BR",
    fx_etaria == "Total"
  ) %>%
  select(epiyear, epiweek, SRAG) %>%
  arrange(epiyear, epiweek)

# Criar eixo contínuo
anos <- sort(unique(srag$epiyear))

srag <- srag %>%
  mutate(
    week_cont = epiweek + (match(epiyear, anos) - 1) * 53
  )

# Posição dos anos no eixo
breaks <- srag %>%
  group_by(epiyear) %>%
  summarise(x = min(week_cont), .groups = "drop")

# Posição da divisão entre 2019 e 2023
divisao <- breaks$x[breaks$epiyear == 2023] - 0.5

# Altura das anotações
ymax <- max(srag$SRAG, na.rm = TRUE)


tiff("plot_BR_SRAG_serie.tiff", units="cm", width=40, height=15, res=300)

# Gráfico
ggplot(srag, aes(x = week_cont, y = SRAG)) +
  
  geom_line(linewidth = 0.8, colour = "#1f78b4") +
  

  annotate(
    "segment",
    x = min(srag$week_cont),
    xend = divisao,
    y = ymax * 1.08,
    yend = ymax * 1.08,
    linewidth = 0.6
  ) +

  annotate(
    "segment",
    x = divisao,
    xend = max(srag$week_cont),
    y = ymax * 1.08,
    yend = ymax * 1.08,
    linewidth = 0.6
  ) +

  annotate(
    "segment",
    x = divisao,
    xend = divisao,
    y = ymax * 1.05,
    yend = ymax * 1.11,
    linewidth = 0.6
  ) +
 
  annotate(
    "text",
    x = mean(c(min(srag$week_cont), divisao)),
    y = ymax * 1.13,
    label = "Pré-pandemia da COVID-19",
    fontface = "bold",
    size = 8
  ) +
  
  # Texto da direita
  annotate(
    "text",
    x = mean(c(divisao, max(srag$week_cont))),
    y = ymax * 1.13,
    label = "Pós-pandemia",
    fontface = "bold",
    size = 8
  ) +
  
  scale_x_continuous(
    breaks = breaks$x,
    labels = breaks$epiyear,
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  
  coord_cartesian(
    ylim = c(0, ymax * 1.18),
    clip = "off"
  ) +
  
  labs(
    x = "Ano epidemiológico",
    y = "Casos de SRAG"
  ) +
  
  theme_bw() +
  theme(plot.margin = margin(30, 10, 10, 10),
        panel.grid.minor = element_blank(),
        axis.text = element_text(size=18),
        axis.title = element_text(size=20),
        strip.background=element_rect(colour = "#f0f0f0", fill = "#f0f0f0"),
        strip.text = element_text(face = "bold", size=12))

dev.off()
