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

pop <- import("C:/Users/tatty/Documents/00_FIOCRUZ/infogripe_code/MEM_SRAG/populacao/projecoes_2024_tab1_idade_simples.xlsx", skip = 5)

pop_br<- pop %>% filter (!LOCAL %in% c("Norte", "Nordeste","Centro-Oeste","Sudeste","Sul", "Brasil")) %>%
  filter(SEXO=="Ambos") %>%
  select(SIGLA, IDADE, '2016','2017','2018','2019','2022','2023', '2024', '2025') %>%
  group_by(SIGLA)  %>%
  summarise(across('2016':'2025',\(x) sum(x, na.rm = TRUE))) %>%
  pivot_longer('2016':'2025',names_to = "epiyear", values_to = "pop") %>%
  mutate(epiyear=as.double(epiyear)) %>%
  rename(DS_UF_SIGLA=SIGLA)


path = "https://raw.githubusercontent.com/infogripe/Boletim_InfoGripe/main/Dados/InfoGripe/casos_semanais_fx_etaria_virus_sem_filtro_febre.csv"
dados <- read.csv2(file = path)

df<- dados %>%
  filter(epiyear>=2016, epiyear<=2025, DS_UF_SIGLA!="BR", fx_etaria=="Total") %>%
  filter(!epiyear %in% c(2020,2021,2022))%>%
  left_join(pop_br, by=c("DS_UF_SIGLA", "epiyear"))%>%
  mutate(i_srag=(SRAG/pop)*100000) %>%
  select(DS_UF_SIGLA,Ano.epidemiológico, Semana.epidemiológica, SRAG, i_srag)


df2<- df %>%
  filter(DS_UF_SIGLA=="SP") %>%
  filter(Ano.epidemiológico %in% c(2018, 2019,2023))


a<-ggplot(df2) +
  geom_line(data=df2,
            aes(x = Semana.epidemiológica , y = i_srag), 
            linewidth = 0.8
  ) +
  #scale_color_manual(values=colorblind_pal()(4)[c(4, 3, 2, 1)])+
  facet_wrap(~Ano.epidemiológico, scales = "free")+
  theme_bw()+
  labs(
    x = "Semana epidemiológica",
    y = 'Incidência de SRAG por 100 mil hab', 
    color = '', 
    fill = ''
  ) +
  theme(axis.text = element_text(size=10),
        axis.title = element_text(size=11),
        strip.background=element_rect(colour = "#f0f0f0", fill = "#f0f0f0"),
        strip.text = element_text(face = "bold", size=12))
  



tiff("plot_SP.tiff", units="cm", width=30, height=10, res=300)

a

dev.off()



sub_fx<- dados %>% 
  filter(DS_UF_SIGLA=="SP", fx_etaria!="Total") %>%
  filter (epiyear %in% c(2018, 2019, 2023)) %>%
  group_by(DS_UF_SIGLA, epiyear, fx_etaria) %>%
  summarise(srag=sum(SRAG, na.rm=TRUE))

tiff("plot_SP_fx_etaria.tiff", units="cm", width=40, height=15, res=300)

ggplot(sub_fx) +
  geom_bar(aes(x=fx_etaria, y=srag), stat="identity")+
  theme_bw()+
  facet_wrap(~epiyear, scale="free")+
  xlab("Faixa etária")+
  ylab("Casos")+
  theme(legend.text = element_text(size=12),
        legend.title = element_blank(),
        axis.title.y = element_text(size=14, vjust = 2, hjust = 0.5, margin = margin(r = 5), face = "bold"),
        axis.title.x = element_text(vjust = -0.5, size=14, face="bold"),
        axis.text.x = element_text(size=10),
        axis.text.y = element_text(size = 10),
        axis.line.x = element_line(color = "black", size = 0.5),
        axis.line.y = element_line(color = "black", size = 0.5),
        strip.text = element_text(size=14, face="bold"),
        strip.background = element_rect(fill = "lightgray", color = NA),
        #  panel.background = element_rect(fill = "white"), 
        panel.border = element_blank(),
        legend.position = "bottom",
        title = element_text(size=12, face="bold"))
  
dev.off()

