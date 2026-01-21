remotes::install_github("rfsaldanha/microdatasus")
library(writexl)
library(geobr)
library(sf)
library(microdatasus)
library(tidyverse)
library(ggplot2)
library(broom)

## 1. SELEÇÃO E LIMPEZA DA BASE DE DADOS
sim_raw <- fetch_datasus( ## filtrando dados do SIM entre 2018 e 2023
  year_start = 2018,
  year_end   = 2023,
  uf         = "PR",
  information_system = "SIM-DO"
)
write_xlsx(sim_raw, "sim_PR_2018_2023.xlsx")
write_xlsx(oncologicos, "sim_onco_PR_2018_2023.xlsx")

oncologicos <- sim_raw %>% ## filtrando apenas os pacientes oncologicos
  filter(substr(CAUSABAS, 1, 1) == "C") %>%
  mutate(cid3 = substr(CAUSABAS, 1, 3))
glimpse(oncologicos)

tipo_ca <- oncologicos %>% ## canceres que mais resultaram em obito
  count(cid3, sort = TRUE) %>%
  mutate(
    proporcao = n / sum(n) * 100
  )
head(tipo_ca, 20)

oncologicos <- oncologicos %>% ## trocando os CIDs por nomes
  mutate(
    cid_topo = substr(CAUSABAS, 1, 3),
    tipo_ca = case_when(
      cid_topo %in% c("C18","C19","C20") ~ "Colorretal",
      cid_topo %in% c("C43","C44") ~ "Pele",
      cid_topo %in% c("C01","C02","C03","C04","C05","C06","C07","C08","C09","C10","C11","C12",
                      "C13","C14","C30", "C31","C32") ~ "Cabeça e pescoço",
      cid_topo %in% c("C16") ~ "Estômago",
      cid_topo %in% c("C15") ~ "Esôfago",
      cid_topo %in% c("C22","C23","C24","C25") ~ "Hepatopancreatobiliar",
      cid_topo == "C34" ~ "Pulmão",
      cid_topo == "C50" ~ "Mama",
      cid_topo == "C61" ~ "Próstata",
      cid_topo == "C53" ~ "Colo",
      cid_topo == c("C71") ~ "Sistema nervoso central",
      TRUE ~ "Outros"
    )
  )
prop.table(table(oncologicos$tipo_ca))

oncologicos <- oncologicos %>% ## variaveis epidemiologicas de interesse
  mutate(
    idade = as.numeric(IDADE),
    sexo = SEXO,
    raca = RACACOR,
    escolaridade = ESC,
    ocupacao = OCUP,
    municipio_residencia = CODMUNRES,
    municipio_ocorrencia = CODMUNOCOR,
    local = LOCOCOR,
    assistemcia = ASSISTMED,
    cirurgia = CIRURGIA
  )

oncologicos <- oncologicos %>% ## formatacao de datas
  mutate(
    data_obito = as.Date(DTOBITO, format = "%d%m%Y"),
    ano_obito  = lubridate::year(data_obito)
  )

## 2. EPIDEMIOLOGIA INICIAL
oncologicos <- oncologicos %>% ## tirando o numero 4 das idades (significa idade em anos)
  mutate(
    idade = ifelse(
      substr(IDADE, 1, 1) == "4",
      as.numeric(substr(IDADE, 2, 3)),
      NA
    )
  )

oncologicos <- oncologicos %>% ## removendo dados de escolaridade que foram omitidos (numero 9)
  mutate(
    escolaridade = ifelse(escolaridade == 9, NA, escolaridade)
  )

summary(oncologicos$idade_anos) ## qual a idade media desses individuos?
table(oncologicos$sexo) ## qual a proporcao de genero desses individuos?
table(oncologicos$raca) ## qual a etnia desses individuos?
table(oncologicos$escolaridade) ## qual a escolaridade desses individuos?
table(oncologicos$n_causas) ## quantos desses obitos foram multicausais?

oncologicos %>% ## periodo pre pandemia, numero de individuos
  filter(ano_obito > 2017 & ano_obito <= 2019) %>%
  count()

oncologicos %>% ## periodo de pandemia, numero de individuos
  filter(ano_obito > 2019 & ano_obito <= 2021) %>%
  count()

oncologicos %>% ## periodo pos pandemia, numero de individuos
  filter(ano_obito > 2021 & ano_obito <= 2023) %>%
  count()

oncologicos %>% ## o numero de obitos aumentou ao longo dos anos?
  count(ano_obito) %>%
  ggplot(aes(ano_obito, n)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Número de óbitos oncológicos por ano no Paraná",
    x = "Ano",
    y = "Quantidade de obitos"
  )

top_mun_obito <- oncologicos %>% ## municipios onde ocorreram mais obitos
  count(municipio_ocorrencia, sort = TRUE)
top_mun_obito

top_local_obito <- oncologicos %>% ## procedencia dos individuos
  count(municipio_residencia, sort = TRUE)
top_local_obito

table(oncologicos$local) ## os obitos prevalesceram em hospital ou domicilio?

oncologicos <- oncologicos %>% ## houve deslocamento antecedendo o obito?
  mutate(
    deslocamento = if_else(
      CODMUNRES != CODMUNOCOR,
      "Fora do município",
      "Mesmo município"
    )
  )
prop.table(table(oncologicos$deslocamento))

# Criando mapas de residencia e obitos
oncologicos <- oncologicos %>%
  mutate(
    ano_obito = year(as.Date(DTOBITO)),
    municipio_residencia = as.numeric(municipio_residencia)
  ) %>%
  filter(ano_obito >= 2018, ano_obito <= 2023)

mapa_ocor <- oncologicos %>%
  count(municipio_residencia, name = "n_obitos")

mun_br <- read_municipality(
  code_muni = "PR",
  year = 2020
)

mun_br <- mun_br %>%
  mutate(code_muni_6 = floor(code_muni / 10))

mapa_sf <- mun_br %>%
  left_join(
    mapa_ocor,
    by = c("code_muni_6" = "municipio_residencia")
  ) %>%
  mutate(
    n_obitos = ifelse(is.na(n_obitos), 0, n_obitos)
  )
summary(mapa_sf$n_obitos)

ggplot(mapa_sf) +
  geom_sf(aes(fill = n_obitos), color = NA) +
  scale_fill_viridis_c(
    option = "plasma",
    trans = "sqrt",
    name = "Óbitos"
  ) +
  labs(
    title = "Procedência dos pacientes que vieram a óbito por causas oncológicas",
    subtitle = "Município de residência – Paraná, 2018–2023",
    caption = "Fonte: SIM/DATASUS"
  ) +
  theme_minimal()

## 3. MULTICAUSALIDADE
oncologicos <- oncologicos %>% ## selecionando as causas de obito (base, intermediaria e imediata)
  mutate(
    n_causas = rowSums(!is.na(select(., LINHAB, LINHAC, LINHAD, LINHAII)))
  )

oncologicos <- oncologicos %>% ## removendo individuos que nao tinham causa de obito registrada
  filter(n_causas > 0)

oncologicos <- oncologicos %>% ## quantas causas de obito cada paciente tem?
  mutate(
    multicausal = n_causas >= 2, 1, 0
  )

causas_long <- oncologicos %>% ## selecionando as causas de obito de forma geral
  select(CODMUNNATU, LINHAA, LINHAB, LINHAC, LINHAD, LINHAII) %>%
  pivot_longer(
    cols = starts_with("LINHA"),
    names_to = "linha",
    values_to = "cid_raw"
  ) %>%
  filter(!is.na(cid_raw), cid_raw != "") %>%
  mutate(
    cid = str_extract_all(cid_raw, "[A-Z][0-9]{2}X?")
  ) %>%
  unnest(cid)

classificar_causa <- function(cid) { ## nomeando as causas de obito mais comuns
  
  cid3 <- substr(cid, 1, 3)
  
  case_when(
    str_starts(cid, "C") ~ "Neoplasia",
    cid %in% c("D0","D1","D2","D3","D4") ~ "Outras neoplasias",
    str_starts(cid, "G") ~ "Doenças neurológicas",
    str_starts(cid, "B") ~ "Micoses oportunistas",
    str_starts(cid, "A") ~ "Causa infecciosa / sepse",
    cid %in% c("I60","I61","I62","I63","I64","I64X","I65","I66","I67","I68","I69") ~ "AVC",
    cid %in% c("J96","J80","J81","R09") ~ "Insuficiência respiratória",
    cid %in% c("J12","J13","J14","J15","J16","J17","J18","J21","J22","J32","J33","J34","N39") ~ "Infecções respiratórias e infecção urinária",
    cid %in% c("J40","J41","J42","J43","J44","J45","J46","J84","J69") ~ "Doenças pulmonares obstrutivas",
    cid %in% c("R57") ~ "Choque",
    cid %in% c("E40","E41","E42","E43","E44","E45","E46") ~ "Desnutrição",
    cid %in% c("K72","K70","K71","K74") ~ "Insuficiência hepática",
    cid %in% c("N17","N18","N19","E87","N19X") ~ "Insuficiência renal",
    cid %in% c("I20","I21","I22","I23","I24","I25") ~ "Doença isquêmica do coração",
    cid %in% c("I44","I45","I46","I47","I48","I48X","I49") ~ "Arritmias",
    cid %in% c("I50") ~ "Insuficiência cardíaca",
    cid %in% c("I10X") ~ "HAS",
    cid %in% c("D84","D70","D70X") ~ "Neutropenia e imunodeficiencia",
    cid %in% c("K56") ~ "Íleo paralítico",
    cid %in% c("Y83","Y84","T80","T81") ~ "Complicações de procedimentos hospitalares",
    cid %in% c("R98","R98X") ~ "Morte sem assistencia",
    cid %in% c("R96","R97","R99","R99X","R50","K92","R68") ~ "Causa mal definida",
    cid %in% c("R64","R64X") ~ "Caquexia",
    cid %in% c("E14","E13","E12","E11","E10") ~ "Diabetes",
    cid %in% c("F17") ~ "Uso de nicotina",
    cid %in% c("F10") ~ "Uso de alcool",
    cid %in% c("R54") ~ "Senilidade",
    TRUE ~ "Outras"
  )
}

causas_long <- causas_long %>% ## nomeando as causas de forma generalizada
  mutate(
    causa_cat = classificar_causa(cid)
  )

frequencias_long = causas_long %>% ## causas generalizadas
  count(causa_cat, sort = TRUE)
head(frequencias_long, n = 20)

## 3.1. Causas imeadiatas de obito
oncologicos %>% ## causas imediatas de obito
  count(LINHAA, sort = TRUE)
head(oncologicos_analise$LINHAA, n = 10)

oncologicos <- oncologicos %>%
  filter(!is.na(LINHAA) & LINHAA != "") %>% ## removendo LINHAA vazia
  mutate(cid_sep = str_extract_all(LINHAA, "[A-Z][0-9]{2}X?")) %>%
  unnest(cid_sep) %>%
  filter(!is.na(cid_sep)) ## removendo NAs

oncologicos <- oncologicos %>%
  mutate(
    causa_imediata = classificar_causa(cid_sep)
  )

oncologicos %>%
  count(causa_imediata, sort = TRUE) %>%
  head(n = 20)

oncologicos %>%
  filter(causa_imediata == "Outras") %>%
  count(cid_sep, sort = TRUE)

## 3.2. Causas intermediarias de obito
oncologicos %>% ## causas intermediarias de obito
  count(LINHAB, sort = TRUE)
unique(oncologicos$LINHAB)

oncologicos %>% ## causas intermediarias de obito
  count(LINHAC, sort = TRUE)
unique(oncologicos$LINHAC)

oncologicos <- oncologicos %>%
  select(LINHAB, LINHAC) %>% ## unindo as duas linhas de causas intermediarias
  pivot_longer(
    cols = everything(),
    names_to = "linha",
    values_to = "causa_intermediaria"
  ) %>%
  filter(!is.na(causa_intermediaria) & causa_intermediaria != "") %>% ## removendo variaveis vazias
  mutate(
    cid_sep2 = str_extract_all(causa_intermediaria, "[A-Z][0-9]{2}X?") ## separando as causas unidas
  ) %>%
  unnest(cid_sep2) %>%
  filter(!is.na(cid_sep2)) ## removendo variaveis NAs

oncologicos <- oncologicos %>%
  mutate(
    causa_intermediaria = classificar_causa(cid_sep2)
  )

oncologicos %>%
  count(causa_intermediaria, sort = TRUE) %>%
  head(n = 20)

oncologicos %>%
  filter(causa_intermediaria == "Outras") %>%
  count(cid_sep2, sort = TRUE)

## 3.3. Causas indiretas / comorbidades
oncologicos %>% ## comorbidades
  count(LINHAII, sort = TRUE)
unique(oncologicos$LINHAII)

oncologicos <- oncologicos %>%
  filter(!is.na(LINHAII) & LINHAII != "") %>% ## removendo LINHAII vazia
  mutate(cid_sep3 = str_extract_all(LINHAII, "[A-Z][0-9]{2}X?")) %>%
  unnest(cid_sep3) %>%
  filter(!is.na(cid_sep3)) ## removendo NAs
head(oncologicos$cid_sep3, n = 10)

oncologicos <- oncologicos %>%
  mutate(
    comorbidades = classificar_causa(cid_sep3)
  )
unique(oncologicos$cid_sep3)

oncologicos %>%
  count(comorbidades, sort = TRUE) %>%
  head(n = 20)

oncologicos %>%
  filter(!is.na(LINHAII) & LINHAII != "") %>%
  summarise(total = n())

oncologicos %>%
  filter(comorbidades == "Outras") %>%
  count(cid_sep3, sort = TRUE)

## 3.4. Causa base de obito
oncologicos %>% ## causas base de obito
  count(LINHAD, sort = TRUE)
unique(oncologicos$LINHAD)

unique(oncologicos$cid_sep4)

oncologicos <- oncologicos %>%
  filter(!is.na(LINHAD) & LINHAD != "") %>% ## removendo variaveis vazias
  mutate(
    cid_sep4 = str_extract_all(LINHAD, "[A-Z][0-9]{2}X?") ## separando as causas unidas
  ) %>%
  unnest(cid_sep4) %>%
  filter(!is.na(cid_sep4)) ## removendo variaveis NAs

oncologicos <- oncologicos %>%
  mutate(
    causa_base = classificar_causa(cid_sep4)
  )

oncologicos %>%
  count(causa_base, sort = TRUE) %>%
  head(n = 20)

oncologicos %>%
  filter(causa_base == "Outras") %>%
  count(cid_sep4, sort = TRUE)

## 4.1 CORRELACOES - Quais fatores estao relacionados à multicausalidade do óbito?
wilcox.test(idade ~ multicausal, data = oncologicos) #SIM - idade
fisher.test(table(oncologicos$sexo, oncologicos$multicausal)) #NÃO - sexo
chisq.test(table(oncologicos$tipo_ca, oncologicos$multicausal)) #SIM - tipo de cancer
chisq.test(table(oncologicos$escolaridade, oncologicos$multicausal)) #SIM - escolaridade
chisq.test(table(oncologicos$raca, oncologicos$multicausal)) #NÃO - etnia

causas_bin <- causas_long %>% ## dicotomizando as causas de obito e separando por paciente
  distinct(CODMUNNATU, causa_cat) %>%
  mutate(presente = 1) %>%
  pivot_wider(
    names_from = causa_cat,
    values_from = presente,
    values_fill = 0
  )

oncologicos <- oncologicos %>%
  left_join(causas_bin, by = "CODMUNNATU")

oncologicos <- oncologicos %>%
  mutate(
    sepse = pmax(
      `Causa infecciosa / sepse`,
      `Infecções respiratórias e infecção urinária`,
      na.rm = TRUE
    )
  )

fisher.test(table(oncologicos$`Neoplasia`, oncologicos$multicausal)) #NÃO - neoplasia
fisher.test(table(oncologicos$`Insuficiência renal`, oncologicos$multicausal)) #SIM - insuf renal
fisher.test(table(oncologicos$`Insuficiência respiratória`, oncologicos$multicausal)) #SIM - insuf respiratória
fisher.test(table(oncologicos$`Insuficiência hepática`, oncologicos$multicausal)) #NÃO - insuf hepática
fisher.test(table(oncologicos$`Insuficiência cardíaca`, oncologicos$multicausal)) #NÃO - insuf cardíaca
fisher.test(table(oncologicos$sepse, oncologicos$multicausal)) #SIM - sepse
fisher.test(table(oncologicos$`Choque`, oncologicos$multicausal)) #NÃO - choque
fisher.test(table(oncologicos$`Uso de nicotina`, oncologicos$multicausal)) #NÃO - nicotina
fisher.test(table(oncologicos$`Uso de alcool`, oncologicos$multicausal)) #SIM - alcool
fisher.test(table(oncologicos$`Doença isquêmica do coração`, oncologicos$multicausal)) #NÃO - DAC
fisher.test(table(oncologicos$`Arritmias`, oncologicos$multicausal)) #NÃO - arritmias
fisher.test(table(oncologicos$`Neutropenia e imunodeficiencia`, oncologicos$multicausal)) #NÃO - neutropenia / imuno
fisher.test(table(oncologicos$`AVC`, oncologicos$multicausal)) #NÃO - AVC
fisher.test(table(oncologicos$`Doenças neurológicas`, oncologicos$multicausal)) #NÃO - neurologico
fisher.test(table(oncologicos$`Doenças pulmonares obstrutivas`, oncologicos$multicausal)) #NÃO - DPOC
fisher.test(table(oncologicos$`HAS`, oncologicos$multicausal)) #NÃO - HAS
fisher.test(table(oncologicos$`Diabetes`, oncologicos$multicausal)) #NÃO - DM
fisher.test(table(oncologicos$`Micoses oportunistas`, oncologicos$multicausal)) #NÃO - micoses oportunistas
fisher.test(table(oncologicos$`Desnutrição`, oncologicos$multicausal)) #SIM - desnutricao
fisher.test(table(oncologicos$`Caquexia`, oncologicos$multicausal)) #SIM - caquexia
fisher.test(table(oncologicos$`Senilidade`, oncologicos$multicausal)) #NÃO - senilidade
fisher.test(table(oncologicos$`Complicações de procedimentos hospitalares`, oncologicos$multicausal)) #NÃO - complicações de procedimentos hospitalares
fisher.test(table(oncologicos$`Morte sem assistencia`, oncologicos$multicausal)) #SIM - morte sem assistencia
fisher.test(table(oncologicos$`Íleo paralítico`, oncologicos$multicausal)) #NÃO - ileo paralitico

oncologicos <- oncologicos %>% ## outras neoplasias entram como referencia para tipo_ca
  mutate(
    falencia_organica = as.factor(falencia_organica),
    falencia_organica = relevel(falencia_organica, ref = "Outros")
  )
levels(oncologicos$tipo_ca)

modelo1 <- glm( ## modelo de regressao 1
  multicausal ~ idade + tipo_ca + escolaridade + sepse +
    `Insuficiência renal` +
    `Insuficiência respiratória` +
    `Desnutrição` +
    `Caquexia` +
    `Uso de alcool` +
    `Morte sem assistencia`,
  family = binomial,
  data = oncologicos
)
summary(modelo1)

exp(cbind( ## OR e IC
  OR = coef(modelo1),
  confint(modelo1)
))

resultados <- tidy( ## extrair resultados do modelo
  modelo1,
  conf.int = TRUE,
  exponentiate = TRUE
) %>%
  filter(term != "(Intercept)") %>%   ## remove intercepto
  mutate(
    Variavel = term,
    OR = estimate,
    IC_inf = conf.low,
    IC_sup = conf.high,
    p_valor = p.value
  )

resultados <- resultados %>% ## titulos para o forest plot
  mutate(
    Variavel = recode(Variavel,
                      "idade" = "Idade",
                      "escolaridade" = "Escolaridade",
                      "raca" = "Etnia",
                      "tipo_caPulmão" = "Brônquios e pulmões",
                      "tipo_caHepatopancreatobiliar" = "Hepatobiliopancreatico",
                      "tipo_caColorretal" = "Cólon e reto",
                      "tipo_caMama" = "Mama",
                      "tipo_caPróstata" = "Próstata",
                      "tipo_caEstômago" = "Estômago",
                      "tipo_caCabeça e pescoço" = "Cabeça e pescoço",
                      "tipo_caEsôfago" = "Esôfago",
                      "tipo_caPele" = "Pele",
                      "tipo_caColo" = "Colo do útero",
                      "tipo_caSistema nervoso central" = "Sistema nervoso central",
                      "falencia_organicaInsuficiência cardíaca" = "Insuficiência cardíaca",
                      "falencia_organicaInsuficiência hepática" = "Insuficiência hepática",
                      "falencia_organicaInsuficiência renal" = "Insuficiência renal",
                      "falencia_organicaInsuficiência respiratória" = "Insuficiência respiratória",
                      "comorbidades_principaisDM" = "Diabetes mellitus",
                      "comorbidades_principaisHAS" = "Hipertensão arterial sistêmica",
                      "comorbidades_principaisDoenças cerebrovasculares" = "Doenças cerebrovasculares",
                      "comorbidades_principaisDoenças isquêmicas do coração" = "Doenças isquêmicas do coração",
                      "comorbidades_principaisDoenças neurológicas" = "Doenças neurológicas",
                      "comorbidades_principaisDoenças pulmonares obstrutivas crônicas" = "Doenças pulmonares obstrutivas crônicas",
                      "comorbidades_principaisOutros" = "Outros",
    )
  )

ggplot(resultados, aes(x = OR, y = reorder(Variavel, OR))) + ## forest plot
  geom_point(size = 3) +
  geom_errorbarh(
    aes(xmin = IC_inf, xmax = IC_sup),
    height = 0.2
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey40"
  ) +
  scale_x_log10() +
  labs(
    x = "Odds Ratio (escala logarítmica)",
    y = "",
    title = "Fatores associados à neoplasia como desfecho imediato",
    subtitle = "Modelo de regressão logística ajustado"
  ) +
  theme_minimal(base_size = 13)

## 4.2 CORRELACOES - Quais fatores estao relacionados à progressao da neoplasia como desfecho imediato?

classificacao_modelo2 <- function(cid) { ## classificando as causas de obito
  
  cid3 <- substr(cid, 1, 3)
  
  case_when(
    str_starts(cid, "C") | cid %in% c("D0","D1","D2","D3","D4") | cid %in% c("R64","R64X") ~ 1,
    TRUE ~ 0
  )
}

classificar_comorbidades_prevs <- function(cid) { ## classificando comorbidades
  
  cid3 <- substr(cid, 1, 3)
  
  case_when(
    str_starts(cid, "G") |
      cid %in% c("I60","I61","I62","I63","I64","I64X","I65","I66","I67","I68","I69") |
      cid %in% c("J40","J41","J42","J43","J44","J45","J46","J84","J69") |
      cid %in% c("I20","I21","I22","I23","I24","I25") |
      cid %in% c("I44","I45","I46","I47","I48","I48X","I49") |
      cid %in% c("I10","I10X") |
      cid %in% c("E10","E11","E12","E13","E14") ~ 1,
    
    TRUE ~ 0
  )
  
}

oncologicos <- oncologicos %>%
  mutate(
    causa_intermediaria_bin = classificar_falencia_organica(cid_sep2)
  )
oncologicos$causa_intermediaria_bin

wilcox.test(idade ~ causa_imediata_bin, data = oncologicos) #SIM - idade
fisher.test(table(oncologicos$sexo, oncologicos$causa_imediata_bin)) #NÃO - sexo
chisq.test(table(oncologicos$tipo_ca, oncologicos$causa_imediata_bin)) #SIM - tipo de cancer
chisq.test(table(oncologicos$escolaridade, oncologicos$causa_imediata_bin)) #SIM - escolaridade
chisq.test(table(oncologicos$raca, oncologicos$causa_imediata_bin)) #SIM - etnia
chisq.test(table(base_final$causa_intermediaria_bin, base_final$causa_imediata_bin)) #SIM - falencia organica
chisq.test(table(base_final$causa_intermediaria_bin, base_final$causa_imediata_bin)) #NÃO - insuf respiratoria isolada
chisq.test(table(base_final$causa_intermediaria_bin, base_final$causa_imediata_bin)) #SIM - insuf renal isolada
chisq.test(table(base_final$causa_intermediaria_bin, base_final$causa_imediata_bin)) #NÃO - insuf hepatica isolada
chisq.test(table(base_final$causa_intermediaria_bin, base_final$falencia_organica)) #NÃO - insuf cardiovascular isolada
chisq.test(table(base_final$outras_causas_bin, base_final$causa_imediata_bin)) #SIM - comorbidades


modelo2 <- glm( ## modelo de regressao 2
  causa_imediata_bin ~ idade + tipo_ca + escolaridade + raca +
    comorbidades_principais + falencia_organica,
  family = binomial,
  data = base_final
)
summary(modelo2)

exp(cbind( ## OR e IC
  OR = coef(modelo2),
  confint(modelo2)
))

oncologicos <- oncologicos %>%
  mutate(id_obito = row_number())

causa_imediata <- oncologicos %>%
  filter(
    !is.na(LINHAA) & LINHAA != "",
    !is.na(idade),
    !is.na(raca),
    !is.na(escolaridade),
    !is.na(tipo_ca)
  ) %>%
  mutate(
    cid = str_extract(LINHAA, "[A-Z][0-9]{2}X?"),
    causa_imediata_bin = classificacao_modelo2(cid)
  ) %>%
  select(
    id_obito,
    causa_imediata_bin,
    idade,
    raca,
    escolaridade,
    tipo_ca
  )

outras_causas <- oncologicos %>%
  filter(!is.na(LINHAII) & LINHAII != "") %>%
  mutate(
    cid = str_extract(LINHAII, "[A-Z][0-9]{2}X?"),
    outras_causas_bin = classificar_comorbidades_prevs(cid)
  ) %>%
  select(id_obito, outras_causas_bin)

causa_intermediaria <- oncologicos %>%
  select(id_obito, LINHAB, LINHAC) %>%
  pivot_longer(cols = c(LINHAB, LINHAC),
               values_to = "cid_txt") %>%
  filter(!is.na(cid_txt) & cid_txt != "") %>%
  mutate(
    cid = str_extract_all(cid_txt, "[A-Z][0-9]{2}X?")
  ) %>%
  unnest(cid) %>%
  mutate(
    falencia = classificar_falencia_organica(cid)
  ) %>%
  group_by(id_obito) %>%
  summarise(
    causa_intermediaria_bin = as.integer(any(falencia == 1))
  )

base_final <- base_final %>%
  left_join(
    oncologicos %>%
      select(falencia_organica, id_obito),
    by = "id_obito"
  )

glimpse(base_final)

oncologicos <- oncologicos %>% ## comorbidades principais nomeando
  filter(!is.na(LINHAII) & LINHAII != "") %>%
  mutate(
    cid_LINHAII = str_extract(LINHAII, "[A-Z][0-9]{2}X?")
  ) %>%
  mutate(
    comorbidades_principais = case_when(
      str_starts(cid_LINHAII, "G") ~ "Doenças neurológicas",
      cid_LINHAII %in% c("I60","I61","I62","I63","I64","I64X","I65","I66","I67","I68","I69") ~ "Doenças cerebrovasculares",
      cid_LINHAII %in% c("J40","J41","J42","J43","J44","J45","J46","J84","J69") ~ "Doenças pulmonares obstrutivas crônicas",
      cid_LINHAII %in% c("I20","I21","I22","I23","I24","I25") ~ "Doenças isquêmicas do coração",
      cid_LINHAII %in% c("I44","I45","I46","I47","I48","I48X","I49") ~ "Arritmias",
      cid_LINHAII %in% c("I10","I10X") ~ "HAS",
      cid_LINHAII %in% c("E10","E11","E12","E13","E14") ~ "DM",
      TRUE ~ "Outros"
    )
  )
unique(oncologicos$comorbidades_principais)

oncologicos$causa_intermediaria

oncologicos <- oncologicos %>% ## falencia organica nomeando
  filter(!is.na(causa_intermediaria) & causa_intermediaria != "") %>%
  mutate(
    falencia_organica = case_when(
      cid_sep2 %in% c("J96","J80","J81","R09") ~ "Insuficiência respiratória",
      cid_sep2 %in% c("K72","K70","K71","K74") ~ "Insuficiência hepática",
      cid_sep2 %in% c("N17","N18","N19","E87","N19X") ~ "Insuficiência renal",
      cid_sep2 %in% c("I50") ~ "Insuficiência cardíaca",
      TRUE ~ "Outros"
    )
  )