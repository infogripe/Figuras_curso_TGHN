library(ggtext)
library(ggplot2)
library(rio)
library(tidyverse)
library(dplyr)
library(geobr)
library(sf)
library(ggthemes)
library(gridExtra)
library(magick)
library(geomtextpath)
library(geofacet)
library(patchwork)

dados_virus <- read.csv2(file = "https://raw.githubusercontent.com/infogripe/Boletim_InfoGripe/main/Dados/InfoGripe/casos_semanais_fx_etaria_virus_sem_filtro_febre.csv")

# Dados nowcast por UF ------------------------------------------------------------------------
dados <- read.csv2(file = "https://raw.githubusercontent.com/infogripe/Boletim_InfoGripe/main/Dados/InfoGripe/estados_e_pais_serie_estimativas_tendencia_sem_filtro_febre.csv")

# Limiar por UF pós covid ---------------------------------------------------------------------
limiar <- import("https://raw.githubusercontent.com/infogripe/Boletim_InfoGripe/main/Dados/InfoGripe/limiares_UF_capitais.csv")

####selecionando limiares por UF e incidencia  
limiar <- limiar %>% 
  filter(escala_reg == "UF") %>%
  filter(escala == "incidencia")

pop_br<- pop %>% filter (!LOCAL %in% c("Norte", "Nordeste","Centro-Oeste","Sudeste","Sul", "Brasil")) %>%
  filter(SEXO=="Ambos") %>%
  select(SIGLA, IDADE, '2023', '2024', '2025', '2026') %>%
  group_by(SIGLA)  %>%
  summarise(across('2023':'2026',\(x) sum(x, na.rm = TRUE))) %>%
  pivot_longer('2023':'2026',names_to = "epiyear", values_to = "pop") %>%
  mutate(epiyear=as.double(epiyear)) %>%
  rename(DS_UF_SIGLA=SIGLA,
         Ano.epidemiológico=epiyear) 

# Arrumando dados por UF ----------------------------------------------------------------------

dados_1<- dados_virus %>%
  filter(Ano.epidemiológico>=2024, fx_etaria=="Total", DS_UF_SIGLA!="BR") %>%
  group_by(SG_UF_NOT, Semana.epidemiológica, Ano.epidemiológico) %>%
  summarise(Casos.semanais.reportados.até.a.última.atualização=sum(SRAG, na.rm = TRUE)) %>% 
  rename(CO_UF=SG_UF_NOT) %>%
  select(CO_UF, Casos.semanais.reportados.até.a.última.atualização, Ano.epidemiológico, Semana.epidemiológica) %>%
  arrange(Ano.epidemiológico, Semana.epidemiológica)%>%
  group_by(CO_UF)%>%
  mutate(sequencia=1:n())%>%
  ungroup()

##juntando com a série de estimativas de nowcasting
dado_now<- dados %>%
  select(!Casos.semanais.reportados.até.a.última.atualização) %>%
  left_join(dados_1, by=c("CO_UF" , "Ano.epidemiológico", "Semana.epidemiológica" )) %>% 
  dplyr::filter(escala == "casos") %>%
  dplyr::filter(Ano.epidemiológico >= 2023)%>%
  dplyr::filter(DS_UF_SIGLA!="BR")%>%
  as.data.frame() %>%
  mutate(
    regiao=DS_UF_SIGLA) %>%
  left_join(pop_br, by=c("DS_UF_SIGLA", "Ano.epidemiológico")) %>%
  mutate(noti=Casos.semanais.reportados.até.a.última.atualização*100000/pop,
         media_m=média.móvel*100000/pop,
         IC95I=IC95I*100000/pop,
         IC95S=IC95S*100000/pop,
         incidencia.estimada=casos.estimados*100000/pop) %>%
  dplyr::select(DS_UF_SIGLA, Ano.epidemiológico, Semana.epidemiológica, média.móvel, casos.estimados,incidencia.estimada,
                media_m, Casos.semanais.reportados.até.a.última.atualização, IC95S, IC95I, noti, regiao, tendência.de.longo.prazo) %>%
  arrange(Ano.epidemiológico, Semana.epidemiológica)%>%
  group_by(DS_UF_SIGLA)%>%
  mutate(sequencia=1:n())%>%
  ungroup()%>%
  
  # mutate(date = ceiling_date(ymd(paste(Ano.epidemiológico, "01", "01", sep = "-")) +
  #                              (Semana.epidemiológica - 1) * 7 - 1, "week", week_start = 7)) %>%
  # mutate(week=date) 
  left_join(limiar) 


####PLotando dados de MG


df<- dado_now %>% filter(Ano.epidemiológico==2026) %>%
  filter(DS_UF_SIGLA=="MG")


# Plotando - todas as faixas etárias ----------------------------------------------------------
png("plot_nowcasting_modulo2_aula2_grafico1.png", height = 6, width = 9, units = 'in', res = 300)

ggplot(data = df) +
  geom_line(
    aes(x = Semana.epidemiológica, y = noti, colour  = "Incidência notificada"), 
    linewidth = 0.7,
    alpha = 0.75) +
#  geom_col(
   # aes(x = Semana.epidemiológica, y = noti, fill = "Incidência notificada"), 
   # color = 'lightblue',
   # alpha = 0.75) +
  geom_line(
    aes(x = Semana.epidemiológica, y = incidencia.estimada, color = "Incidência estimada"), 
    linewidth = 0.7
  ) +
  scale_color_manual(
    values = c("Incidência estimada" = '#ee2400',
               "Incidência notificada"= "black")
  ) +
  geom_ribbon(
    data = df, 
    aes(x = Semana.epidemiológica, ymin = IC95I, ymax = IC95S, fill = "Intervalo de Credibilidade"), 
    alpha = 0.2) +
  scale_fill_manual(
    values = c("Intervalo de Credibilidade" = '#ffb09c')
  ) +
  scale_x_continuous(breaks = seq(1, 53, by=9))+
  # scale_x_continuous(
  #   breaks = seq(1, max(df$sequencia), by = 12),
  #   labels = function(x) {
  # Converter sequencia para semana epidemiológica
  # Se sequencia <= 52: mantém como está (ano 2024)
  # Se sequencia > 52: subtrai 52 (ano 2025)
  #    semana_epi = ifelse(x <= 52, x, x - 52)
  #     return(as.character(semana_epi))
  #     }
  #   ) +
  geom_texthline(
    yintercept = df$muito_alto,
    label = "Muito alto",
    linetype = 2,
    hjust = 0.05,
    vjust = -0.05,
    color = "black",
    linecolor = "#a6611a",
    size = 4
  ) +
  geom_texthline(
    yintercept = df$alto,
    label = "Alto",
    linetype = 2,
    hjust = 0.05,
    vjust = -0.05,
    color = "black",
    linecolor="#BE8B44",
    size = 4
  ) +
  geom_texthline(
    yintercept = df$moderado,
    label = "Moderado",
    linetype = 2,
    hjust = 0.05,
    vjust = -0.05,
    color = "black",
    linecolor = "#dfc27d",
    size = 4
  ) +
  geom_texthline(
    yintercept = df$baixo,
    label = "Baixo",
    linetype = 2,
    hjust = 0.05,
    vjust = -0.05,
    color = "black",
    linecolor = "#018571",
    size = 4
  ) +
  labs(
    x = "Semana epidemiológica",
    y = 'Incidência de SRAG (por 100 mil hab) ', 
    color = '', 
    fill = ''
  ) +
  ggtitle(
    ""
  ) +
  
  # scale_x_date(
  #   date_breaks = paste(date_break, "weeks"),
  #   date_labels = "%U",
  #   limits = c(min(date_ticks), max(date_ticks))
  # ) + 
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = rel(1.2), hjust = 0.5),
    text = element_text(),
    panel.background = element_rect(colour = NA),
    plot.background = element_rect(colour = NA),
    panel.border = element_rect(colour = NA),
    axis.title = element_text(face = "bold",size = rel(1.2)),
    axis.title.y = element_text(angle = 90, vjust = 2),
    axis.title.x = element_text(vjust = -0.2),
    axis.text = element_text(), 
    axis.line = element_line(colour = "black"),
    axis.ticks = element_line(),
    panel.grid.major = element_line(colour = "#f0f0f0"),
    panel.grid.minor = element_blank(),
    legend.key = element_rect(colour = NA),
    legend.position = "bottom",
    legend.direction = "vertical",
    legend.key.size= unit(0.4, "cm"),
    legend.spacing = unit(0, "cm"),
    legend.title = element_text(face = "italic", size = rel(1)),
    legend.text = element_text(size = rel(1.3)),
    plot.margin = margin(2, 2, 2, 2, unit = 'pt'),
    strip.background=element_rect(colour = "#f0f0f0", fill = "#f0f0f0"),
    strip.text = element_text(face = "bold")
  ) +
  guides(fill = guide_legend(nrow = 1, title = NULL),
         color = guide_legend(nrow = 1, , title = NULL)) +
  # labs(
  #  caption = "<img src='https://gitlab.fiocruz.br/lsbastos/infogripe_code/-/raw/main/MEM_SRAG/plots/infogripe.png' width='60'/>"
  # ) +
  #theme(
  #  plot.caption = element_markdown(hjust = 1, size = 10),
  #  plot.margin = margin(20, 20, 10, 10)
  #  )
  # labs(caption = "<img src='https://gitlab.fiocruz.br/lsbastos/infogripe_code/-/raw/main/MEM_SRAG/plots/infogripe.png' width='100'/>") +
  theme(plot.caption = element_markdown())

dev.off()



######Figura desafio Tela 1

df<- dado_now %>% filter(Ano.epidemiológico==2026) %>%
  filter(DS_UF_SIGLA=="MG")


# Plotando - todas as faixas etárias ----------------------------------------------------------
png("plot_LImiares_desafio_TELA1.png", height = 6, width = 9, units = 'in', res = 300)

ggplot(data = df) +
  geom_col(
    aes(x = Semana.epidemiológica, y = noti, fill = "Incidência notificada"), 
    color = 'lightblue',
    alpha = 0.75) +
  geom_line(
    aes(x = Semana.epidemiológica, y = media_m, color = "Média Móvel"), 
    linewidth = 0.6
  ) +
  scale_color_manual(
    values = c("Média Móvel" = 'black')
  ) +
  geom_ribbon(
    aes(x = Semana.epidemiológica, ymin = IC95I, ymax = IC95S, fill = "Incidência estimada"), 
    alpha = 0.2) +
  scale_fill_manual(
    values = c("Incidência estimada"='#184E77',
               "Incidência notificada" = 'lightblue')
  ) +
  scale_x_continuous(breaks = seq(1, 53, by=9))+
  # scale_x_continuous(
  #   breaks = seq(1, max(df$sequencia), by = 12),
  #   labels = function(x) {
  # Converter sequencia para semana epidemiológica
  # Se sequencia <= 52: mantém como está (ano 2024)
  # Se sequencia > 52: subtrai 52 (ano 2025)
  #    semana_epi = ifelse(x <= 52, x, x - 52)
  #     return(as.character(semana_epi))
  #     }
  #   ) +
  geom_texthline(
    yintercept = df$muito_alto,
    label = "Muito alto",
    linetype = 2,
    hjust = 0.05,
    vjust = -0.05,
    color = "black",
    linecolor = "#a6611a",
    size = 4
  ) +
  geom_texthline(
    yintercept = df$alto,
    label = "Alto",
    linetype = 2,
    hjust = 0.05,
    vjust = -0.05,
    color = "black",
    linecolor="#BE8B44",
    size = 4
  ) +
  geom_texthline(
    yintercept = df$moderado,
    label = "Moderado",
    linetype = 2,
    hjust = 0.05,
    vjust = -0.05,
    color = "black",
    linecolor = "#dfc27d",
    size = 4
  ) +
  geom_texthline(
    yintercept = df$baixo,
    label = "Baixo",
    linetype = 2,
    hjust = 0.05,
    vjust = -0.05,
    color = "black",
    linecolor = "#018571",
    size = 4
  ) +
  labs(
    x = "Semana epidemiológica",
    y = 'Incidência de SRAG (por 100 mil hab) ', 
    color = '', 
    fill = ''
  ) +
  ggtitle(
    ""
  ) +
  
  # scale_x_date(
  #   date_breaks = paste(date_break, "weeks"),
  #   date_labels = "%U",
  #   limits = c(min(date_ticks), max(date_ticks))
  # ) + 
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = rel(1.2), hjust = 0.5),
    text = element_text(),
    panel.background = element_rect(colour = NA),
    plot.background = element_rect(colour = NA),
    panel.border = element_rect(colour = NA),
    axis.title = element_text(face = "bold",size = rel(1.2)),
    axis.title.y = element_text(angle = 90, vjust = 2),
    axis.title.x = element_text(vjust = -0.2),
    axis.text = element_text(), 
    axis.line = element_line(colour = "black"),
    axis.ticks = element_line(),
    panel.grid.major = element_line(colour = "#f0f0f0"),
    panel.grid.minor = element_blank(),
    legend.key = element_rect(colour = NA),
    legend.position = "bottom",
    legend.direction = "vertical",
    legend.key.size= unit(0.4, "cm"),
    legend.spacing = unit(0, "cm"),
    legend.title = element_text(face = "italic", size = rel(1)),
    legend.text = element_text(size = rel(1.3)),
    plot.margin = margin(2, 2, 2, 2, unit = 'pt'),
    strip.background=element_rect(colour = "#f0f0f0", fill = "#f0f0f0"),
    strip.text = element_text(face = "bold")
  ) +
  guides(fill = guide_legend(nrow = 1, title = NULL),
         color = guide_legend(nrow = 1, , title = NULL)) +
  # labs(
  #  caption = "<img src='https://gitlab.fiocruz.br/lsbastos/infogripe_code/-/raw/main/MEM_SRAG/plots/infogripe.png' width='60'/>"
  # ) +
  #theme(
  #  plot.caption = element_markdown(hjust = 1, size = 10),
  #  plot.margin = margin(20, 20, 10, 10)
  #  )
  # labs(caption = "<img src='https://gitlab.fiocruz.br/lsbastos/infogripe_code/-/raw/main/MEM_SRAG/plots/infogripe.png' width='100'/>") +
  theme(plot.caption = element_markdown())

dev.off()
