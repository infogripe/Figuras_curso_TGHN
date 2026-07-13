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
###Pop

pop <- import("C:/Users/tatty/Documents/00_FIOCRUZ/infogripe_code/MEM_SRAG/populacao/projecoes_2024_tab1_idade_simples.xlsx", skip = 5)

pop_br<- pop %>% filter (!LOCAL %in% c("Norte", "Nordeste","Centro-Oeste","Sudeste","Sul", "Brasil")) %>%
  filter(SEXO=="Ambos") %>%
  select(SIGLA, IDADE, '2023', '2024', '2025') %>%
  group_by(SIGLA)  %>%
  summarise(across('2023':'2025',\(x) sum(x, na.rm = TRUE))) %>%
  pivot_longer('2023':'2025',names_to = "epiyear", values_to = "pop") %>%
  mutate(epiyear=as.double(epiyear)) %>%
  rename(DS_UF_SIGLA=SIGLA)


path = "https://raw.githubusercontent.com/infogripe/Boletim_InfoGripe/main/Dados/InfoGripe/casos_semanais_fx_etaria_virus_sem_filtro_febre.csv"
dados <- vroom(file = path)

df<- dados %>%
    filter(epiyear>=2023, epiyear<=2025, DS_UF_SIGLA!="BR", fx_etaria=="Total") %>%
    group_by(DS_UF_SIGLA, epiyear)%>%
    summarise(SRAG=sum(SRAG, na.rm = TRUE))%>%
    left_join(pop_br, by=c("DS_UF_SIGLA", "epiyear"))%>%
    mutate(i_srag=(SRAG/pop)*100000) %>%
    group_by(DS_UF_SIGLA)%>%
    summarise(SRAG=sum(SRAG, na.rm = TRUE),
              inci=mean(i_srag, na.rm = TRUE))


mapa<-read_state()

summa_sf <- mapa %>%
  mutate(DS_UF_SIGLA=abbrev_state)%>%
  left_join(df, by="DS_UF_SIGLA")%>%
  sf::st_as_sf()



a<-tm_shape(summa_sf) +
  tm_polygons(
    fill="inci",
    fill.scale = tm_scale_intervals(style="jenks"),
    fill.legend = tm_legend(title = "Incidência média\npor 100 mil hab",
                            position=tm_pos_in(0.76, 0.4)))+
  tm_layout(
    legend.title.fontface =  "bold",
    legend.title.size=0.5,
    legend.text.size =0.5,
    frame = FALSE
  )

b<-tm_shape(summa_sf) +
  tm_polygons(
    fill="SRAG",
    fill.scale = tm_scale_intervals(style="jenks"),
    fill.legend = tm_legend(title = "Número de casos",
                            position=tm_pos_in(0.76, 0.4)))+
  tm_layout(
    legend.title.fontface =  "bold",
    legend.title.size=0.5,
    legend.text.size = 0.5,
    frame = FALSE
  )


tiff("teste.tiff", units="mm", width=180, height=100, res=300)

tmap_arrange(b, a, ncol = 2)

dev.off()
