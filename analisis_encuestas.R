library(rvest)
library(tidyverse)

promedio_elpais <- data.frame(
  dia = as.Date("2026-10-15", "%Y-%m-%d"):as.Date("2026-11-23", "%Y-%m-%d"),
  psoe = c(26.5, 26.6, 26.6, 26.6, 26.6, 26.6, 26.6, 26.8, 26.8, 26.8, 26.9, 26.9,
           26.9, 26.9, 26.9, 26.6, 26.8, 26.7, 26.7, 26.5, 27.2, 27.1, 26.9, 26.9,
           27.1, 27.1, 27.1, 27.1, 27.2, 27.3, 27.5, 27.6, 27.7, 27.9, 28, 28.3, 28.5, 28.9, 28.9, 29),
  pp = c(31.8, 31.4, 31.4, 31.4, 31.4, 31.4, 31.4, 31.1, 30.9, 31, 31, 31, 31,
        #15     16    17    18    19    20    21    22    23   24  25  26  27
         30.9,30.9, 30.9, 30.9, 31, 30.9, 31.1, 31, 31.2, 31.1, 31.1, 31.1,
        #28   29    30    31    1    2    3     4      5    6     7     8 
         31.1, 31.1,   31, 31, 31.2, 31.2, 31.2, 31.2, 31.0, 31.1, 31.1, 31.2, 31.4, 31.4, 31.5),
        # 9     10    11   12   13    14    15    16    17    18    19    20    21    22    23
  vox = c(18.9, 19, 19, 19, 19, 19, 19, 19.2, 19.2, 19.2, 19.2, 19.2, 19.2, 19.3,
          19.3, 19.3, 19.3, 19.4, 19.4, 19.5, 19.1, 19, 19.1, 19.1, 19, 19, 19,
          19, 19.1, 18.9, 18.9, 18.9, 18.8, 18.7, 18.7, 18.5, 18.3, 18.1, 18, 17.9),
  fa = c(7, 7.2, 7.2, 7.2, 7.2, 7.2, 7.2, 7.2, 7.2, 7.2, 7.1, 7.1, 7.1, 7, 7, 7.1,
         7, 7, 7.1, 7.1, 6.9, 6.9, 7, 7, 7, 7, 7, 6.9, 6.9, 6.8, 6.8, 6.7, 6.7, 6.7,
         6.7, 6.9, 6.8, 6.7, 6.8, 6.8),
  aa = c(0.9, 0.9, 0.9, 0.9, 0.9, 0.9, 0.9, 1, 1, 1, 1.1, 1.1, 1.1, 1.2, 1.2, 1.3,
         1.3, 1.3, 1.4, 1.4, 1.4, 1.4, 1.5, 1.5, 1.6, 1.6, 1.6, 1.7, 1.7, 1.7,
         1.7, 1.7, 1.7, 1.7, 1.7, 1.8, 1.8, 1.8, 1.8, 1.8),
  salf = c(1.7, 1.6, 1.6, 1.6, 1.6, 1.6, 1.6, 1.6, 1.6, 1.6, 1.9, 1.9, 1.9, 1.9, 1.9,
          #15   16    17   18   19   20   21   22  23    24   25   26  27   28   29
           2, 2, 2.1, 2.1, 2, 1.9, 1.8, 1.8, 1.8, 1.8, 1.8, 1.8, 1.8, 1.8, 1.8, 1.8,
        # 30 31   1   2    3   4    5    6    7    8    9   10    11   12   13  14
           1.9, 1.9, 1.9, 1.9, 1.9, 1.8, 1.8, 1.8,  1.8 ),
        #  15   16    17   18   19   20   21   22   23
  otros = c(11.1, 11.2, 11.2, 11.2, 11.2, 11.2, 11.2, 10.9, 11.2, 11.1, 10.8, 10.8,
            10.8, 10.7, 10.7, 10.9, 10.9, 10.7, 10.6, 10.6, 10.7, 10.8, 10.9, 10.9,
            10.8, 10.8, 10.8, 10.8, 10.8, 10.7, 10.7, 10.6, 10.6, 10.7, 10.6, 10.4,
            10.4, 10.3, 10.3, 10.2),
  podemos = c(2, 2, 2, 2, 2, 2, 2, 2.2, 2.1, 2.1, 2.1, 2.1, 2.1, 2.1, 2.1, 2, 2,
              1.9, 1.9, 2, 1.9, 1.8, 1.7, 1.7, 1.6, 1.6, 1.6, 1.6, 1.5, 1.5, 1.5,
              1.4, 1.4, 1.3, 1.3, 1.2, 1.1, 1.1, 1.1, 1.1)
)

wiki <- url("https://en.wikipedia.org/wiki/Opinion_polling_for_the_2026_Spanish_general_election")
wiki2 <- rvest::read_html(wiki)
tablas <- html_table(wiki2)

encuestas_oct <- tablas[[1]] 
encuestas_ene_sep <- tablas[[2]]

partidos <- c("pp", "psoe", "vox", "FA", "FV",
              "erc", "junts", "bildu", "pnv", "bng",
              "cc", "AA", "pod", "SALF")

colnames(encuestas_oct)[5:19] <-
  c(partidos, "Lead")

enc_oct <- encuestas_oct[-c(1:4),] %>% mutate(
  pp_esc = str_sub(pp, 5, -1),
  pp = str_sub(pp, 1, 4),
  psoe_esc = str_sub(psoe, 5, -1),
  psoe = str_sub(psoe, 1, 4),
  vox_esc = str_sub(vox, 5, -1),
  vox = str_sub(vox, 1, 4),
  FA_esc = str_sub(FA, 4, -1),
  FA = str_sub(FA, 1, 3),
  FV_esc = str_sub(FV, 4, -1),
  FV = str_sub(FV, 1, 3),
  erc_esc = str_sub(erc, 4, -1),
  erc = str_sub(erc, 1, 3),
  junts_esc = str_sub(junts, 4, -1),
  junts = str_sub(junts, 1, 3),
  bildu_esc = str_sub(bildu, 4, -1),
  bildu = str_sub(bildu, 1, 3),
  pnv_esc = str_sub(pnv, 4, -1),
  pnv = str_sub(pnv, 1, 3),
  bng_esc = str_sub(bng, 4, -1),
  bng = str_sub(bng, 1, 3),
  cc_esc = str_sub(cc, 4, -1),
  cc = str_sub(cc, 1, 3),
  AA_esc = str_sub(AA, 4, -1),
  AA = str_sub(AA, 1, 3),
  pod_esc = str_sub(pod, 4, -1),
  pod = str_sub(pod, 1, 3),
  SALF_esc = str_sub(SALF, 4, -1),
  SALF = str_sub(SALF, 1, 3),
) %>% mutate(FV = ifelse(FA == FV, NA, FV)) %>%
  mutate(`Sample size` = str_remove_all(`Sample size`, ",")) %>%
  mutate(encuestadora = str_split(`Polling firm/Commissioner`, "/",
                                  simplify = TRUE)[,1],
         encuestadora = str_split(encuestadora, "\\[", simplify = T)[,1],
         modo_adm = factor(encuestadora,
                           levels = c("40dB"                  ,"Public First"  , "Sondaxe",  
                                      "Sigma Dos"          ,"EM-Analytics", "SW Demoscopia" ,  
                                      "SocioMétrica"     ,"IMOP"   , "InvyMark",           
                                       "Target Point"     , "Data10"       ,  "NC Report",         
                                       "Winston"         , "DYM"            ,  "GAD3",               
                                       "Ateneo del Dato", "Celeste-Tel" ,  "YouGov",                 
                                       "CIS (Descifrando la Guerra)", "CIS (Target Point)"    ,  "CIS (Opina 360)",            
                                       "CIS (Ateneo del Dato)"      , "CIS"                   ,  "Hamalgama Métrica",
                                       "Vox"          , "PSOE"                  ,  "More in Common"   ,
                                      "Metroscopia", "Ipsos", "Infortécnica",
                                      "GESOP", "AtlasIntel", "Cluster17", "Convergent Opinion", "PP"),
                           labels = c("online", #40db
                                      "online", #public first
                                      "tlf+online", #sondaxe
                                      "tlf+online", #sigma dos
                                      "online", #electomania
                                      "tlf", #sw demoscopia
                                      "online", #sociometrica
                                      "tlf+online", #imop
                                      NA, #invymark
                                      "online", #target point
                                      "tlf+online", #data10
                                      "tlf+online", #nc report
                                      "online", #winston
                                      "online", #dym
                                      "tlf", #gad3
                                      "online", #ateneo del dato
                                      "tlf", #celeste-tel
                                      "online", #yougov
                                      rep("tlf", 5), #CIS y reestimaciones
                                      "tlf", #hamalgama metrica
                                      "tlf", #interna de Vox
                                      NA, #interna del PSOE
                                      "online", #more in common
                                      NA, #metroscopia (bueno, el tiillo de metroscopia diciendo algo random en TV)
                                      "tlf+online" , # ipsos
                                      "tlf", # infortecnica
                                      "tlf", # GESOP
                                      "online", #AtlasIntel
                                      "online", #Cluster17
                                      "online", #Convergent Opinion
                                      NA #interna del PP
                                      ))) %>%
  mutate(inicio = str_split(`Fieldwork date`, "–", simplify = TRUE)[,1],
         fin = str_split(`Fieldwork date`, "–", simplify = TRUE)[,2],
         mes = str_split(`Fieldwork date`, " ", simplify = TRUE)[,2]) %>%
  mutate(inicio = ifelse(nchar(mes) == 3 & fin != "", paste(inicio, mes, sep = " "),
                         inicio)) %>%
  mutate(fin = ifelse(fin == "", inicio, fin)) %>%
  select(-mes) %>%
  mutate(inicio = as.Date(paste0(inicio, "."), format = "%d %b"),
         fin = as.Date(paste0(fin, "."), format = "%d %b"),
         duracion = fin - inicio + 1,
         marca_clase_fecha = inicio + duracion/2) %>%
  mutate_at(3:19, as.numeric)

#### CORRECCIÓN A LA ALMERIENSE: PONDERAMOS SEGÚN LAS ENTREVISTAS QUE ESTÉN HACIÉNDOSE CADA DÍA  ####

enc_oct_sincis <- enc_oct %>% filter(!str_detect(encuestadora, "CIS")) %>%
  mutate(fa = FA + ifelse(is.na(FV), 0, FV)) %>%
  #TRUNCAMOS LAS QUE TENGAN TRABAJO DE CAMPO > 15 DÍAS
  mutate(inicio = ifelse(duracion > 15, as.Date(fin) - 15, as.Date(inicio)))
  #%>% filter(modo_adm != "online")

fechas <- as.Date("2026-10-01", "%Y-%m-%d"):as.Date("2026-11-23", "%Y-%m-%d")

pro_almeriense <- data.frame(fin = fechas) %>%
  mutate(n_psoe = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$psoe)) *
                        enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_pp = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$pp)) *
                      enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_vox = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$vox)) *
                       enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_fa = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$fa)) *
                      enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_aa = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$AA)) *
                      enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_pod = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$pod)) *
                                              enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_salf = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$SALF)) *
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_erc = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$erc)) *
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_junts = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$junts)) *
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_bildu = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$bildu)) *
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_pnv = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$pnv)) *
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_bng = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$bng)) *
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         n_cc = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$cc)) *
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T)),
         
         psoe = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$psoe)) *
                                              enc_oct_sincis$psoe *
                                                enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_psoe,
         pp = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$pp)) *
                                            enc_oct_sincis$pp *
                                              enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_pp,
         vox = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$vox)) *
                                             enc_oct_sincis$vox *
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_vox,
         fa = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$FA)) *
                                            enc_oct_sincis$fa *
                                              enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_fa,
         aa = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$AA)) *
                                            enc_oct_sincis$AA *  
                                              enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_aa,
         pod = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$pod)) *
                                            enc_oct_sincis$pod *  
                                            enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_pod,
         salf = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$SALF)) *
                                             enc_oct_sincis$SALF *  
                                             enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_salf,
         erc = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$erc)) *
                                              enc_oct_sincis$erc *  
                                              enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_erc,
         junts = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$junts)) *
                                              enc_oct_sincis$junts *  
                                              enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_junts,
         bildu = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$bildu)) *
                                               enc_oct_sincis$bildu *  
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_bildu,
         pnv = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$pnv)) *
                                               enc_oct_sincis$pnv *  
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_pnv,
         bng = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$bng)) *
                                               enc_oct_sincis$bng *  
                                               enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_bng,
         cc = sapply(fin, function(x) sum((enc_oct_sincis$inicio <= x & enc_oct_sincis$fin >= x & !is.na(enc_oct_sincis$cc)) *
                                             enc_oct_sincis$cc *  
                                             enc_oct_sincis$`Sample size`/as.numeric(enc_oct_sincis$duracion), na.rm = T))/n_cc
         )

# CORREGIR HOUSE EFFECTS QUITANDO LA ENCUESTADORA EN CADA ITERACIÓN

bucle_corrector <- function(datos, partido, empresa){
  datos_orig <- datos
  datos <- datos %>% filter(encuestadora != empresa)
  fechas <- as.Date("2026-10-01", "%Y-%m-%d"):as.Date("2026-11-23", "%Y-%m-%d")
  n = sapply(fechas, function(x) sum((datos$inicio <= x & datos$fin >= x & !is.na(datos[,partido])) *
                                         datos$`Sample size`/as.numeric(datos$duracion), na.rm = T))
  part = sapply(fechas, function(x) sum((datos$inicio <= x & datos$fin >= x & !is.na(datos[,partido])) *
                                       datos[,partido] *
                                       datos$`Sample size`/as.numeric(datos$duracion), na.rm = T))/n
  
  houseeffect <- datos_orig %>% mutate(fin = as.numeric(fin)) %>% left_join(data.frame(fin = fechas, part, n), by = "fin") %>%
    filter(encuestadora == empresa) %>%
    rename(partido_ok = partido) %>%
    mutate(he = partido_ok - part) %>%
    pull(he)
  ret <- median(houseeffect)
  return(ret)
}

he_almeriense <- sapply(unique(enc_oct_sincis$encuestadora), function(j){
  sapply(c("psoe", "pp", "vox", "fa", "AA", "SALF",
           "pod", "erc", "junts", "bildu", "pnv", "bng", "cc"),
         function(i){
           bucle_corrector(enc_oct_sincis, partido = i, empresa = j)
         })
})
he_almeriense <- t(he_almeriense) %>% as.data.frame() %>%
  mutate_all(function(x) ifelse(is.finite(x), x, 0)) %>%
  mutate(encuestadora = row.names(.)) %>%
  left_join(enc_oct_sincis %>% group_by(encuestadora) %>%
              summarise(n = n()), by = "encuestadora")
  

enc_sin_he <- enc_oct_sincis %>% left_join(he_almeriense, by = "encuestadora") %>%
  mutate(factor_mult = ifelse(n/10 > 1, 1, n/10)) %>%
  mutate(psoe = psoe.x - psoe.y*factor_mult,
         pp = pp.x - pp.y*factor_mult,
         vox = vox.x - vox.y*factor_mult,
         fa = fa.x - fa.y*factor_mult,
         AA = AA.x - AA.y*factor_mult,
         SALF = SALF.x - SALF.y*factor_mult,
         pod = pod.x - pod.y*factor_mult, 
         erc = erc.x - erc.y*factor_mult,
         junts = junts.x - junts.y*factor_mult,
         bildu = bildu.x - bildu.y*factor_mult, 
         pnv = pnv.x - pnv.y*factor_mult, 
         bng = bng.x - bng.y*factor_mult, 
         cc = cc.x - cc.y*factor_mult
         )

pro_almeriense_corr <- data.frame(fin = fechas) %>%
  mutate(n_psoe = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$psoe)) *
                                                enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_pp = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$pp)) *
                                              enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_vox = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$vox)) *
                                               enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_fa = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$fa)) *
                                              enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_aa = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$AA)) *
                                              enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_pod = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$pod)) *
                                               enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_salf = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$SALF)) *
                                                enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_erc = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$erc)) *
                                               enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_junts = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$junts)) *
                                                 enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_bildu = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$bildu)) *
                                                 enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_pnv = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$pnv)) *
                                               enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_bng = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$bng)) *
                                               enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         n_cc = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$cc)) *
                                              enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T)),
         
         psoe = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$psoe)) *
                                              enc_sin_he$psoe *
                                              enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_psoe,
         pp = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$pp)) *
                                            enc_sin_he$pp *
                                            enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_pp,
         vox = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$vox)) *
                                             enc_sin_he$vox *
                                             enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_vox,
         fa = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$FA)) *
                                            enc_sin_he$fa *
                                            enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_fa,
         aa = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$AA)) *
                                            enc_sin_he$AA *  
                                            enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_aa,
         pod = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$pod)) *
                                             enc_sin_he$pod *  
                                             enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_pod,
         salf = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$SALF)) *
                                              enc_sin_he$SALF *  
                                              enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_salf,
         erc = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$erc)) *
                                             enc_sin_he$erc *  
                                             enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_erc,
         junts = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$junts)) *
                                               enc_sin_he$junts *  
                                               enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_junts,
         bildu = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$bildu)) *
                                               enc_sin_he$bildu *  
                                               enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_bildu,
         pnv = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$pnv)) *
                                             enc_sin_he$pnv *  
                                             enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_pnv,
         bng = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$bng)) *
                                             enc_sin_he$bng *  
                                             enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_bng,
         cc = sapply(fin, function(x) sum((enc_sin_he$inicio <= x & enc_sin_he$fin >= x & !is.na(enc_sin_he$cc)) *
                                            enc_sin_he$cc *  
                                            enc_sin_he$`Sample size`/as.numeric(enc_sin_he$duracion), na.rm = T))/n_cc
  )

#### PROMEDIO A LA AMERICANA (ponderación descendente) ####

# Esta función calcula los pesos de cada encuesta cada día, de ahí lo de "pesaor"
pesaor <- function(fecha, datos, partido, shrinkage = 8){
  faltantes <- which(is.na(datos[,partido]))
  if(length(faltantes) > 0)  datos <- datos[-faltantes,]
  distancia_a_fecha <- as.numeric(fecha - datos$fin)
  distancia_a_fecha[which(distancia_a_fecha < 0)] <- shrinkage 
  peso1 <- 1 - ifelse(distancia_a_fecha>shrinkage, shrinkage, distancia_a_fecha)/shrinkage
  peso2 <- peso1 * datos$`Sample size` / sum(peso1 * datos$`Sample size`, na.rm = T)
  estim <- sum(datos[,partido] * peso2, na.rm = T)
  return(estim)
}

enc_americana <- enc_oct_sincis

pro_americana <- data.frame(fin = as.Date(min(enc_americana$fin):max(enc_americana$fin))) %>%
  mutate(psoe =   sapply(fin, function(x) pesaor(x, enc_americana, "psoe")) ,
            pp =  sapply(fin, function(x) pesaor(x, enc_americana, "pp")  ) ,
            vox = sapply(fin, function(x) pesaor(x, enc_americana, "vox"))  ,
            fa =  sapply(fin, function(x) pesaor(x, enc_americana, "fa")),
            AA =  sapply(fin, function(x) pesaor(x, enc_americana, "AA")),
         erc =  sapply(fin, function(x) pesaor(x, enc_americana, "erc")),
         junts =  sapply(fin, function(x) pesaor(x, enc_americana, "junts")),
         bildu =  sapply(fin, function(x) pesaor(x, enc_americana, "bildu")),
         pnv =  sapply(fin, function(x) pesaor(x, enc_americana, "pnv")),
         bng =  sapply(fin, function(x) pesaor(x, enc_americana, "bng")),
         cc =  sapply(fin, function(x) pesaor(x, enc_americana, "cc")),
         pod =  sapply(fin, function(x) pesaor(x, enc_americana, "pod")),
         SALF =  sapply(fin, function(x) pesaor(x, enc_americana, "SALF"))
  )

# CORREGIR HOUSE EFFECTS QUITANDO LA ENCUESTADORA EN CADA ITERACIÓN

bucle_corrector_am <- function(datos, partido, empresa){
  datos_orig <- datos
  datos <- datos %>% filter(encuestadora != empresa)
  fechas <- as.Date(min(datos$fin):max(datos$fin))
  part <- sapply(fechas, function(x) pesaor(x, datos, partido))
  
  houseeffect <- datos_orig %>% mutate(fin = as.numeric(fin)) %>%
    left_join(data.frame(fin = as.double(fechas), part), by = "fin") %>%
    filter(encuestadora == empresa) %>%
    rename(partido_ok = partido) %>%
    mutate(he = partido_ok - part) %>%
    pull(he)
  ret <- median(houseeffect)
  return(ret)
}

he_americana <- sapply(unique(enc_americana$encuestadora), function(j){
  sapply(c("psoe", "pp", "vox", "fa", "AA", "SALF",
           "pod", "erc", "junts", "bildu", "pnv", "bng", "cc"),
         function(i){
           bucle_corrector_am(enc_americana, partido = i, empresa = j)
         })
})
he_americana <- t(he_americana) %>% as.data.frame() %>%
  mutate_all(function(x) ifelse(is.finite(x), x, 0)) %>%
  mutate(encuestadora = row.names(.)) %>%
  left_join(enc_oct_sincis %>% group_by(encuestadora) %>%
              summarise(n = n()), by = "encuestadora")


enc_sin_he_am <- enc_americana %>% left_join(he_americana, by = "encuestadora") %>%
  mutate(factor_mult = ifelse(n/10 > 1, 1, n/10)) %>%
  mutate(psoe = psoe.x - psoe.y*factor_mult,
         pp = pp.x - pp.y*factor_mult,
         vox = vox.x - vox.y*factor_mult,
         fa = fa.x - fa.y*factor_mult,
         AA = AA.x - AA.y*factor_mult,
         SALF = SALF.x - SALF.y*factor_mult,
         pod = pod.x - pod.y*factor_mult, 
         erc = erc.x - erc.y*factor_mult,
         junts = junts.x - junts.y*factor_mult,
         bildu = bildu.x - bildu.y*factor_mult, 
         pnv = pnv.x - pnv.y*factor_mult, 
         bng = bng.x - bng.y*factor_mult, 
         cc = cc.x - cc.y*factor_mult
  )

pro_americana_corr <- data.frame(fin = as.Date(min(enc_sin_he_am$fin):max(enc_sin_he_am$fin))) %>%
  mutate(psoe =   sapply(fin, function(x) pesaor(x, enc_sin_he_am, "psoe")) ,
         pp =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "pp")  ) ,
         vox = sapply(fin, function(x) pesaor(x, enc_sin_he_am, "vox"))  ,
         fa =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "fa")),
         AA =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "AA")),
         erc =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "erc")),
         junts =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "junts")),
         bildu =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "bildu")),
         pnv =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "pnv")),
         bng =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "bng")),
         cc =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "cc")),
         pod =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "pod")),
         SALF =  sapply(fin, function(x) pesaor(x, enc_sin_he_am, "SALF"))
  )
