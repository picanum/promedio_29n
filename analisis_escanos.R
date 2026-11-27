library(tidyverse)

datos_circuns <- read.csv("datos_circuns.csv")
votos_a_partidos <- read.csv("datos_totales.csv")
datos_partis <- read.csv("datos_partis.csv")

# Función para calcular escaños
dhondt <- function(x, nombres = NULL, escanos, umbral){
  partidos_que_entran <- which(x/sum(x) >= umbral)
  x <- x[partidos_que_entran]
  if(!is.null(nombres)) nombres <- nombres[partidos_que_entran]
  if("otros" %in% nombres){
    otros <- which(nombres == "otros")
    x <- x[-otros]
    nombres <- nombres[-otros]
  }
  temp1 <- sort(sapply(1:escanos, function(i) x/i), decreasing=T)[1:escanos]
  mat <- matrix(sapply(1:escanos, function(i) x/i), ncol = length(x), byrow=T)
  if(is.null(nombres)){
    colnames(mat) <- names(x)
  }
  else{
    colnames(mat) <- nombres
  }
  Escaños <- NULL
  for(i in 1:escanos){
    Escaños <- c(Escaños, colnames(mat)[which(mat[i,] >= min(temp1))])
  }
  ret <- sort(table(Escaños),decreasing=T)
  bailongos <- mat %>% as.data.frame() %>% mutate(escano = 1:escanos) %>%
    pivot_longer(-escano, names_to = "partido", values_to = "voto") %>%
    arrange(desc(voto)) %>% mutate(n = 1:n()) %>% filter(n %in% c(escanos, escanos+1) |
                                                           (voto >= voto[which(n==escanos)]-1 &
                                                              voto <= voto[which(n==escanos)]+1))
  return(list("matriz" = mat, "escanos" = ret, "bailongos" = bailongos))
}

#### ULTIMAS ESTIMACIONES ####

#### AMERICANA ####

ultima_estim_ame <- pro_americana_corr %>% pivot_longer(-fin, names_to = "variable", values_to = "valor") %>%
  filter(fin == max(fin) & variable %in% c("psoe", "pp", "vox", "fa", "AA", "SALF",
                                           "pod",
                                           "erc", "junts", "bildu", "pnv", "bng", "cc",
                                           "pp", "fa", "otros"))
ultima_estim_ame[14,1] <- as.Date("2026-11-23")
ultima_estim_ame[14,2] <- "otros"
ultima_estim_ame[14,3] <- 100-sum(ultima_estim_ame$valor,na.rm = T)
ultima_estim_ame$valor[which(ultima_estim_ame$variable == "fa")] <-
  ultima_estim_ame$valor[which(ultima_estim_ame$variable == "fa")] +
  ultima_estim_ame$valor[which(ultima_estim_ame$variable == "AA")] +
  ultima_estim_ame$valor[which(ultima_estim_ame$variable == "pod")] 

#### ALMERIENSE ####

ultima_estim_alm <- pro_almeriense_corr %>% 
  rename("AA" = "aa", "SALF" = "salf") %>%
  pivot_longer(-fin, names_to = "variable", values_to = "valor") %>%
  filter(fin == max(fin) & variable %in% c("psoe", "pp", "vox", "fa", "AA", "SALF",
                                           "pod",
                                           "erc", "junts", "bildu", "pnv", "bng", "cc",
                                           "pp", "fa", "otros"))
ultima_estim_alm[14,1] <- as.numeric(as.Date("2026-11-23"))
ultima_estim_alm[14,2] <- "otros"
ultima_estim_alm[14,3] <- 100-sum(ultima_estim_alm$valor,na.rm = T)
ultima_estim_alm$valor[which(ultima_estim_alm$variable == "fa")] <-
  ultima_estim_alm$valor[which(ultima_estim_alm$variable == "fa")] +
  ultima_estim_alm$valor[which(ultima_estim_alm$variable == "AA")] +
  ultima_estim_alm$valor[which(ultima_estim_alm$variable == "pod")] 

# LA FUNCIÓN PRINCIPAL: EL REPARTIDOR DE ESCAÑOS
                       
repartidor_de_escanos <- function(ultima_estim = ultima_estim,
                                  votos_a_partidos = votos_a_partidos,
                                  datos_circuns = datos_circuns,
                                  datos_partis = datos_partis,
                                  preelect_cis = preelect_cis){
  
  # Primero calculamos el cambio en voto a nivel nacional
  cambio_votos <- votos_a_partidos %>% group_by(partido) %>% summarise(porc_voto = sum(porc_voto),
                                                                       escanos = sum(Diputados)) %>%
    left_join(ultima_estim, by = c("partido" = "variable")) %>%
    mutate(cambio_abs = valor-porc_voto,
           cambio_rel = valor/porc_voto) %>%
    filter(partido != "AA")
  
  # Y aquí hacemos el trasvase uniforme: porcentajes en 2026 asumiendo que en cada provincia
  # se mueven igual que en el global nacional entre 2023 y 2026
  nuevos_votos <- datos_circuns %>% left_join(cambio_votos %>% select(partido, cambio_rel), by = "partido") %>%
    group_by(partido, provincia) %>% summarise(porc_voto = sum(porc_voto),
                                               Diputados = sum(Diputados),
                                               cambio_rel = mean(cambio_rel)) %>%
    mutate(nuevo_voto = porc_voto * cambio_rel) %>% ungroup() %>% filter(!is.na(cambio_rel))
  
  #### ANDALUCÍA: DE DÓNDE SALEN LOS DE AA? A QUIEN LE QUITAMOS? ####
  # Lo miramos con los microdatos del CIS
  
  proc_aa <- preelect_cis %>% filter(INTENCIONGR == "Adelante Andalucía") %>%
    group_by(RECUERDO) %>% summarise(n = sum(PESOCCAA)) %>% ungroup() %>%
    mutate(pr = round(100*n/sum(n),1))
  
  proc_global <- data.frame(round(prop.table(table(preelect_cis$RECUERDO[
    which(preelect_cis$CCAA == "Andalucía")
  ]))*100,1))
  
  proc_real_andalucia <- data.frame(
    recuerdo = c("psoe", "pp", "vox", "otros", "fa", #"no_voto",
                 "no_cuenta"),
    porc = c(1467501, 1596044, 671507, 4383018 - 1467501 - 1596044 - 525371 - 671507,
             525371, 2227177+59446+322669)/(6669641+322669)
  )
  
  porcentaje_aa <- ultima_estim$valor[which(ultima_estim$variable == "AA")]/0.1765
  
  mordiscos_aa <- proc_aa %>% left_join(proc_global, by = c("RECUERDO" = "Var1")) %>%
    filter(RECUERDO != "No recuerda") %>% mutate(pr = round(100*pr/sum(pr),1)) %>%
    mutate(recuerdo = factor(RECUERDO,
                             levels = levels(RECUERDO),
                             labels = c("psoe", "pp", "vox",
                                        "otros", "fa",
                                        rep("otros",9),
                                        "no_cuenta",#"no_voto",
                                        rep("no_cuenta",2),
                                        "no_cuenta",#"no_voto",
                                        rep("no_cuenta",2)))) %>%
    group_by(recuerdo) %>% 
    summarise(Freq = sum(Freq), pr = sum(pr)) %>%
    mutate(coc = pr/Freq) %>% left_join(proc_real_andalucia, by = "recuerdo") %>%
    mutate(porc_entreaa = porc*coc) %>%
    mutate(porc_entreaa = porc_entreaa/sum(porc_entreaa)*porcentaje_aa/100) %>%
    mutate(mordisco = 1-(porc-porc_entreaa)/porc)
  
  votos_aa_antiguos <-
    (nuevos_votos$porc_voto[which(nuevos_votos$provincia %in% provincias$andalucia &
                                    nuevos_votos$partido == "fa")] * mordiscos_aa$mordisco[which(mordiscos_aa$recuerdo == "fa")] + 
       nuevos_votos$porc_voto[which(nuevos_votos$provincia %in% provincias$andalucia &
                                      nuevos_votos$partido == "pp")] * mordiscos_aa$mordisco[which(mordiscos_aa$recuerdo == "pp")] +
       nuevos_votos$porc_voto[which(nuevos_votos$provincia %in% provincias$andalucia &
                                      nuevos_votos$partido == "psoe")] * mordiscos_aa$mordisco[which(mordiscos_aa$recuerdo == "psoe")] +
       nuevos_votos$porc_voto[which(nuevos_votos$provincia %in% provincias$andalucia &
                                      nuevos_votos$partido == "otros")] * mordiscos_aa$mordisco[which(mordiscos_aa$recuerdo == "otros")])
  peso_part_andalucia <- c(324405, 644801, 455564, 509486,
                           260861, 373657, 798557, 1075133)/4442464
  
  filas_a_meter <- (nrow(nuevos_votos)+1):(nrow(nuevos_votos)+8)
  nuevos_votos[filas_a_meter,1] <- rep("aa",8)
  nuevos_votos[filas_a_meter,2] <- provincias$andalucia
  nuevos_votos[filas_a_meter,3] <- votos_aa_antiguos
  nuevos_votos[filas_a_meter,5] <- porcentaje_aa/sum(votos_aa_antiguos*peso_part_andalucia)
  nuevos_votos[filas_a_meter,6] <- votos_aa_antiguos * porcentaje_aa/sum(votos_aa_antiguos*peso_part_andalucia)
  
  for(i in provincias$andalucia){
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "fa"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "fa"),
                                               "nuevo_voto"] * (1-mordiscos_aa$mordisco[which(mordiscos_aa$recuerdo == "fa")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "pp"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "pp"),
                                               "nuevo_voto"] * (1-mordiscos_aa$mordisco[which(mordiscos_aa$recuerdo == "pp")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "psoe"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "psoe"),
                                               "nuevo_voto"] * (1-mordiscos_aa$mordisco[which(mordiscos_aa$recuerdo == "psoe")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "otros"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "otros"),
                                               "nuevo_voto"] * (1-mordiscos_aa$mordisco[which(mordiscos_aa$recuerdo == "otros")])
    nuevos_votos[which(nuevos_votos$provincia == i), "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i), "nuevo_voto"] *
      100/sum(nuevos_votos[which(nuevos_votos$provincia == i), "nuevo_voto"])
  }
  
  #### Y AHORA SALF ####
  # En todas las provincias menos Vizcaya, Guipúzcoa, Cantabria, Ciudad Real, Girona y Lleida
  
  provincias_donde_salf <- unique(nuevos_votos$provincia)[which(unique(nuevos_votos$provincia) %in%
                                                                  c("girona", "lleida", "bizkaia", "gipuzkoa", "ciudad-real", "cantabria", NA) == F)]
  
  proc_salf <- preelect_cis %>% filter(INTENCIONGR == "Se Acabó La Fiesta") %>%
    group_by(RECUERDO) %>% summarise(n = sum(PESO)) %>% ungroup() %>%
    mutate(pr = round(100*n/sum(n),1))
  
  proc_global_salf <- data.frame(round(prop.table(table(preelect_cis$RECUERDO))*100,1))
  
  porcentaje_salf <- ultima_estim$valor[which(ultima_estim$variable == "SALF")] /
    (datos_partis %>% filter(provincia %in% provincias_donde_salf) %>% summarise(votos = sum(votos))/
       sum(datos_partis$votos))
  porcentaje_salf <- unlist(c(porcentaje_salf[1]))
  
  mordiscos_salf <- proc_salf %>% left_join(proc_global_salf, by = c("RECUERDO" = "Var1")) %>%
    filter(RECUERDO != "No recuerda" & RECUERDO != "N.C.") %>% mutate(pr = round(100*pr/sum(pr),1)) %>%
    mutate(recuerdo = factor(RECUERDO,
                             levels = levels(RECUERDO),
                             labels = c("psoe", "pp", "vox",
                                        "otros", "fa", "cc", "erc", "junts", "bng", "pp", "pnv", "bildu",
                                        rep("otros",2),
                                        "no_cuenta",#"no_voto",
                                        rep("no_cuenta",2),
                                        "no_cuenta",#"no_voto",
                                        rep("no_cuenta",2)))) %>%
    group_by(recuerdo) %>% 
    summarise(Freq = sum(Freq), pr = sum(pr)) %>%
    mutate(coc = pr/Freq) %>% left_join(votos_a_partidos %>%
                                          group_by(partido) %>%
                                          summarise(porc_voto = sum(porc_voto)/100,
                                                    escanos = sum(Diputados)), by = c("recuerdo" = "partido")) %>%
    mutate(porc_entresalf = porc_voto*coc) %>%
    mutate(porc_entresalf = porc_entresalf/sum(porc_entresalf,na.rm = T)*porcentaje_salf/100) %>%
    mutate(mordisco = 1-(porc_voto-porc_entresalf)/porc_voto)

  # Este bucle obviamente se puede optimizar bastante más
  
  votos_salf_antiguos <- c()
  for(i in provincias_donde_salf){
    votos_salf_antiguos[i] <- nuevos_votos$porc_voto[which(nuevos_votos$provincia == i
                                                           & nuevos_votos$partido == "fa")] * 
      mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "fa")] + 
      nuevos_votos$porc_voto[which(nuevos_votos$provincia == i
                                   & nuevos_votos$partido == "pp")] * 
      mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "pp")] + 
      ifelse(sum(nuevos_votos$provincia == i & nuevos_votos$partido == "vox")==0, 0,
             nuevos_votos$porc_voto[which(nuevos_votos$provincia == i
                                          & nuevos_votos$partido == "vox")] * 
               mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "vox")]) +
      nuevos_votos$porc_voto[which(nuevos_votos$provincia == i
                                   & nuevos_votos$partido == "psoe")] * 
      mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "psoe")] +
      nuevos_votos$porc_voto[which(nuevos_votos$provincia == i
                                   & nuevos_votos$partido == "otros")] * 
      mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "otros")] +
      ifelse(sum(nuevos_votos$provincia == i & nuevos_votos$partido == "cc")==0, 0,
             nuevos_votos$porc_voto[which(nuevos_votos$provincia == i
                                          & nuevos_votos$partido == "cc")]) * 
      mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "cc")] + 
      ifelse(sum(nuevos_votos$provincia == i & nuevos_votos$partido == "junts")==0, 0,
             nuevos_votos$porc_voto[which(nuevos_votos$provincia == i
                                          & nuevos_votos$partido == "junts")]) * 
      mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "junts")] + 
      ifelse(sum(nuevos_votos$provincia == i & nuevos_votos$partido == "pnv")==0, 0,
             nuevos_votos$porc_voto[which(nuevos_votos$provincia == i
                                          & nuevos_votos$partido == "pnv")] * 
               mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "pnv")])
  }
  
  peso_part_salf <- datos_partis %>% filter(provincia %in% provincias_donde_salf) %>%
    mutate(porc_votos = votos/sum(votos))
  peso_part_salf <- data.frame(provincia = names(votos_salf_antiguos)) %>% left_join(peso_part_salf) %>% pull(porc_votos)
  
  
  filas_a_meter <- (nrow(nuevos_votos)+1):(nrow(nuevos_votos)+46)
  nuevos_votos[filas_a_meter,1] <- rep("salf",46)
  nuevos_votos[filas_a_meter,2] <-
    unique(nuevos_votos$provincia)[-which(unique(nuevos_votos$provincia) %in%
                                            c("girona", "lleida", "bizkaia", "gipuzkoa", "ciudad-real", "cantabria", NA))]
  nuevos_votos[filas_a_meter,3] <- votos_salf_antiguos
  nuevos_votos[filas_a_meter,5] <- porcentaje_salf/sum(votos_salf_antiguos*peso_part_salf)
  nuevos_votos[filas_a_meter,6] <- votos_salf_antiguos * porcentaje_salf/sum(votos_salf_antiguos*peso_part_salf)
  
  for(i in provincias_donde_salf){
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "fa"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "fa"),
                                               "nuevo_voto"] * (1-mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "fa")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "pp"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "pp"),
                                               "nuevo_voto"] * (1-mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "pp")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "psoe"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "psoe"),
                                               "nuevo_voto"] * (1-mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "psoe")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "otros"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "otros"),
                                               "nuevo_voto"] * (1-mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "otros")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "vox"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "vox"),
                                               "nuevo_voto"] * (1-mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "vox")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "cc"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "cc"),
                                               "nuevo_voto"] * (1-mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "cc")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "junts"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "junts"),
                                               "nuevo_voto"] * (1-mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "junts")])
    nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "pnv"),
                 "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "pnv"),
                                               "nuevo_voto"] * (1-mordiscos_salf$mordisco[which(mordiscos_salf$recuerdo == "pnv")])
    nuevos_votos[which(nuevos_votos$provincia == i), "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i), "nuevo_voto"] *
      100/sum(nuevos_votos[which(nuevos_votos$provincia == i), "nuevo_voto"])
  }
  
  #### VOX NO SE PRESENTÓ EN SC TENERIFE EN 2023. HAY QUE CORREGIR TAMBIÉN ####
  
  proc_voxtf <- preelect_cis %>% filter(INTENCIONGR == "VOX" & PROV == "Santa Cruz de Tenerife") %>%
    # Hay gente en SC Tenerife que dice haber votado a Vox en 2023....... los quitamos
    # Sería asumir mecanismo MCAR. Lo mejor sería imputar con algún modelo predictivo.
    filter(RECUERDO != "VOX") %>%
    group_by(RECUERDO) %>% summarise(n = sum(PESOPROV)) %>% ungroup() %>%
    mutate(pr = round(100*n/sum(n),1))
  
  proc_global_voxtf <- data.frame(round(prop.table(table(preelect_cis$RECUERDO[
    which(preelect_cis$PROV == "Santa Cruz de Tenerife")
  ]))*100,1))
  
  porcentaje_vox <- ultima_estim$valor[which(ultima_estim$variable == "vox")] 
  
  mordiscos_voxtf <- proc_voxtf %>% left_join(proc_global_voxtf, by = c("RECUERDO" = "Var1")) %>%
    filter(RECUERDO != "No recuerda" & RECUERDO != "N.C.") %>% mutate(pr = round(100*pr/sum(pr),1)) %>%
    mutate(recuerdo = factor(RECUERDO,
                             levels = levels(RECUERDO),
                             labels = c("psoe", "pp", "vox",
                                        "otros", "fa", "cc", "erc", "junts", "bng", "pp", "pnv", "bildu",
                                        rep("otros",2),
                                        "no_cuenta",#"no_voto",
                                        rep("no_cuenta",2),
                                        "no_cuenta",#"no_voto",
                                        rep("no_cuenta",2)))) %>%
    group_by(recuerdo) %>% 
    summarise(Freq = sum(Freq), pr = sum(pr)) %>%
    mutate(coc = pr/Freq) %>% left_join(votos_a_partidos %>%
                                          group_by(partido) %>%
                                          summarise(porc_voto = sum(porc_voto)/100,
                                                    escanos = sum(Diputados)), by = c("recuerdo" = "partido")) %>%
    mutate(porc_entrevoxtf = porc_voto*coc) %>%
    mutate(porc_entrevoxtf = porc_entrevoxtf/sum(porc_entrevoxtf,na.rm = T)*porcentaje_vox/100) %>%
    mutate(mordisco = 1-(porc_voto-porc_entrevoxtf)/porc_voto)
  
  votos_voxtf_antiguos <- nuevos_votos$porc_voto[which(nuevos_votos$provincia == "santa-cruz-de-tenerife"
                                                       & nuevos_votos$partido == "psoe")] * 
    mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "psoe")] + 
    nuevos_votos$porc_voto[which(nuevos_votos$provincia == "santa-cruz-de-tenerife"
                                 & nuevos_votos$partido == "pp")] * 
    mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "pp")] + 
    nuevos_votos$porc_voto[which(nuevos_votos$provincia == "santa-cruz-de-tenerife"
                                 & nuevos_votos$partido == "fa")] * 
    mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "fa")] + 
    nuevos_votos$porc_voto[which(nuevos_votos$provincia == "santa-cruz-de-tenerife"
                                 & nuevos_votos$partido == "otros")] * 
    mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "otros")] +
    nuevos_votos$porc_voto[which(nuevos_votos$provincia == "santa-cruz-de-tenerife"
                                 & nuevos_votos$partido == "cc")] * 
    mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "cc")]
  
  filas_a_meter <- (nrow(nuevos_votos)+1)
  nuevos_votos[filas_a_meter,1] <- "vox"
  nuevos_votos[filas_a_meter,2] <- "santa-cruz-de-tenerife"
  # En este caso no hay que ajustar nada porque ya esta estimación sería la actual para esta provincia
  # (las de AA y SALF también pero en ese caso el ajuste era para que la media ponderada 
  # casara con la media de todo el país)
  nuevos_votos[filas_a_meter,5] <- cambio_votos$cambio_rel[which(cambio_votos$partido == "vox")]
  nuevos_votos[filas_a_meter,6] <- votos_voxtf_antiguos
  nuevos_votos[filas_a_meter,3] <- votos_voxtf_antiguos/cambio_votos$cambio_rel[which(cambio_votos$partido == "vox")]
  
  i <- "santa-cruz-de-tenerife"
  
  nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "fa"),
               "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "fa"),
                                             "nuevo_voto"] * (1-mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "fa")])
  nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "pp"),
               "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "pp"),
                                             "nuevo_voto"] * (1-mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "pp")])
  nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "psoe"),
               "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "psoe"),
                                             "nuevo_voto"] * (1-mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "psoe")])
  nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "otros"),
               "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "otros"),
                                             "nuevo_voto"] * (1-mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "otros")])
  nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "cc"),
               "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i & nuevos_votos$partido == "cc"),
                                             "nuevo_voto"] * (1-mordiscos_voxtf$mordisco[which(mordiscos_voxtf$recuerdo == "cc")])
  nuevos_votos[which(nuevos_votos$provincia == i), "nuevo_voto"] <- nuevos_votos[which(nuevos_votos$provincia == i), "nuevo_voto"] *
    100/sum(nuevos_votos[which(nuevos_votos$provincia == i), "nuevo_voto"])
  
  #### POR ÚLTIMO, PODEMOS ####
  # Aquí lo vamos a hacer fácil: al espacio FA+Pod realizado al principio le quitamos lo correspondiente a Pod
  # Todas menos Canarias, Catalunya y Com. Valenciana
  # En Teruel y Ceuta va Podemos pero no FA: les damos todo el voto de FA a ellos
  # En Melilla no va ni FA ni Podemos: lo dejo como está (no va a disputar el escaño, da igual)
  
  filas_a_meter <- (nrow(nuevos_votos)+1):(nrow(nuevos_votos)+40)
  nuevos_votos[filas_a_meter,1] <- rep("pod",40)
  nuevos_votos[filas_a_meter,2] <-
    unique(nuevos_votos$provincia)[-which(unique(nuevos_votos$provincia) %in%
                                            c("las-palmas", "santa-cruz-de-tenerife",
                                              "alicante", "valencia", "castellon",
                                              "barcelona", "girona", "lleida", "tarragona",
                                              "illes-balears", "ciudad-de-ceuta", "teruel", NA))]
  mordisco_pod <- ultima_estim$valor[which(ultima_estim$variable == "pod")]/
    (ultima_estim$valor[which(ultima_estim$variable == "fa")]-
       ultima_estim$valor[which(ultima_estim$variable == "AA")])
  
  for(i in unlist(c(nuevos_votos[filas_a_meter,2]))){
    nuevos_votos$nuevo_voto[which(nuevos_votos$partido == "pod" & nuevos_votos$provincia == i)] <-
      nuevos_votos$nuevo_voto[which(nuevos_votos$partido == "fa" & nuevos_votos$provincia == i)]*mordisco_pod
    nuevos_votos$nuevo_voto[which(nuevos_votos$partido == "fa" & nuevos_votos$provincia == i)] <-
      nuevos_votos$nuevo_voto[which(nuevos_votos$partido == "fa" & nuevos_votos$provincia == i)]*(1-mordisco_pod)
  }
  
  nuevos_votos$partido[which(nuevos_votos$partido == "fa" & nuevos_votos$provincia == "teruel")] <- "pod"
  nuevos_votos$partido[which(nuevos_votos$partido == "fa" &
                               nuevos_votos$provincia == "ciudad-de-ceuta")] <- "pod"
  
  # Ya que estamos cambiamos también el nombre a las candidaturas
  # En Canarias, UPC. En Com. Valenciana, FV. En Baleares, Ara Mes
  
  nuevos_votos$partido[which(nuevos_votos$partido == "fa" &
                               nuevos_votos$provincia %in% c("las-palmas", "santa-cruz-de-tenerife"))] <-
    "upc"
  nuevos_votos$partido[which(nuevos_votos$partido == "fa" &
                               nuevos_votos$provincia %in% c("alicante", "valencia", "castellon"))] <-
    "fv"
  nuevos_votos$partido[which(nuevos_votos$partido == "fa" &
                               nuevos_votos$provincia %in% c("illes-balears"))] <-
    "mes"
  
  #Quedan todavía por corregir las provincias sin SALF:
  nuevos_votos[which(nuevos_votos$provincia == "girona"), "nuevo_voto"] <-
    nuevos_votos[which(nuevos_votos$provincia == "girona"), "nuevo_voto"] *
    100/sum(nuevos_votos[which(nuevos_votos$provincia == "girona"), "nuevo_voto"])
  
  nuevos_votos[which(nuevos_votos$provincia == "bizkaia"), "nuevo_voto"] <-
    nuevos_votos[which(nuevos_votos$provincia == "bizkaia"), "nuevo_voto"] *
    100/sum(nuevos_votos[which(nuevos_votos$provincia == "bizkaia"), "nuevo_voto"])
  
  nuevos_votos[which(nuevos_votos$provincia == "gipuzkoa"), "nuevo_voto"] <-
    nuevos_votos[which(nuevos_votos$provincia == "gipuzkoa"), "nuevo_voto"] *
    100/sum(nuevos_votos[which(nuevos_votos$provincia == "gipuzkoa"), "nuevo_voto"])
  
  nuevos_votos[which(nuevos_votos$provincia == "lleida"), "nuevo_voto"] <-
    nuevos_votos[which(nuevos_votos$provincia == "lleida"), "nuevo_voto"] *
    100/sum(nuevos_votos[which(nuevos_votos$provincia == "lleida"), "nuevo_voto"])
  
  nuevos_votos[which(nuevos_votos$provincia == "ciudad-real"), "nuevo_voto"] <-
    nuevos_votos[which(nuevos_votos$provincia == "ciudad-real"), "nuevo_voto"] *
    100/sum(nuevos_votos[which(nuevos_votos$provincia == "ciudad-real"), "nuevo_voto"])
  
  nuevos_votos[which(nuevos_votos$provincia == "cantabria"), "nuevo_voto"] <-
    nuevos_votos[which(nuevos_votos$provincia == "cantabria"), "nuevo_voto"] *
    100/sum(nuevos_votos[which(nuevos_votos$provincia == "cantabria"), "nuevo_voto"])
  
  #### Y POR FIN, LOS ESCAÑOS ####
  
  escanos_provincias <- c(
    "comunidad-de-madrid" = 38,
    "barcelona" = 32,
    "valencia" = 16,
    "alicante" = 12,
    "sevilla" = 12,
    "malaga" = 12,
    "region-de-murcia" = 10,
    "a-coruna" = 8,
    "illes-balears" = 8,
    "bizkaia" = 8,
    "cadiz" = 8,
    "las-palmas" = 8,
    "asturias" = 7,
    "granada" = 7,
    "pontevedra" = 7,
    "zaragoza" = 7,
    "santa-cruz-de-tenerife" = 7,
    "almeria" = 6,
    "cordoba" = 6,
    "gipuzkoa" = 6,
    "girona" = 6,
    "tarragona" = 6,
    "toledo" = 6,
    "badajoz" = 5,
    "cantabria" = 5,
    "castellon" = 5,
    "ciudad-real" = 5,
    "huelva" = 5,
    "jaen" = 5,
    "comunidad-foral-de-navarra" = 5,
    "valladolid" = 5,
    "alava" = 4,
    "albacete" = 4,
    "burgos" = 4,
    "caceres" = 4,
    "la-rioja" = 4,
    "leon" = 4,
    "lleida" = 4,
    "lugo" = 4,
    "ourense" = 4,
    "salamanca" = 4,
    "avila" = 3,
    "cuenca" = 3,
    "guadalajara" = 3,
    "huesca" = 3,
    "palencia" = 3,
    "segovia" = 3,
    "teruel" = 3,
    "zamora" = 3,
    "soria" = 2,
    "ciudad-de-ceuta" = 1,
    "ciudad-de-melilla" = 1
  )
  
  matriz_dhondt <- list()
  for(i in names(escanos_provincias)){
    matriz_dhondt[[i]] <- dhondt(x = nuevos_votos$nuevo_voto[which(nuevos_votos$provincia == i)],
                                 nombres = nuevos_votos$partido[which(nuevos_votos$provincia == i)],
                                 escanos = escanos_provincias[i], umbral = 0.03)
    matriz_dhondt[[i]]$voto.estimado <- nuevos_votos[which(nuevos_votos$provincia == i),c("partido", "nuevo_voto")]
  }
  return(matriz_dhondt)
}

# El CIS ha sacado los microdatos de la preelectoral. Justo a tiempo.
# Para ejecutar este script hay que descargarlo del CIS, claro.
preelect_cis <- foreign::read.spss("3584.sav", to.data.frame = T)

# Sacamos los "escenarios centrales" (valores más probables):
escanos_ame <- repartidor_de_escanos(ultima_estim = ultima_estim_ame,
                      votos_a_partidos = votos_a_partidos,
                      datos_circuns = datos_circuns,
                      datos_partis = datos_partis,
                      preelect_cis = preelect_cis)

escanos_alm <- repartidor_de_escanos(ultima_estim = ultima_estim_alm,
                                     votos_a_partidos = votos_a_partidos,
                                     datos_circuns = datos_circuns,
                                     datos_partis = datos_partis,
                                     preelect_cis = preelect_cis)

do.call(rbind.data.frame, lapply(escanos_alm_29n, function(x){
  longitud <- length(x$escanos)
  if(longitud == 1){
    ret <- data.frame(Escaños = names(x$escanos), Freq = x$escanos)
  } else{
    ret <- data.frame(x$escanos)
  }
  return(ret)
  })
) %>% group_by(Escaños) %>% summarise(total = sum(Freq))

# Y ahora las simulaciones para cuantificar la incertidumbre:
                       
simulaciones <- function(preds){

  preds2 <- rnorm(ncol(preds), preds[1,], preds[2,])
  preds2 <- preds2 * 100/sum(preds2)
  names(preds2) <- colnames(preds)
  
  escanos_sims <- repartidor_de_escanos(ultima_estim = data.frame(
    variable = names(preds2),
    valor = preds2) %>%
      add_row(variable = "otros", valor = 100-sum(preds2)),
    votos_a_partidos = votos_a_partidos,
    datos_circuns = datos_circuns,
    datos_partis = datos_partis,
    preelect_cis = preelect_cis)
  
  ret <- do.call(rbind.data.frame, lapply(escanos_sims, function(x){
    longitud <- length(x$escanos)
    if(longitud == 1){
      ret <- data.frame(Escaños = names(x$escanos), Freq = x$escanos)
    } else{
      ret <- data.frame(x$escanos)
    }
    return(ret)
  })
  ) %>% group_by(Escaños) %>% summarise(total = sum(Freq))
  
  return(as.data.frame(ret))
}

# No son muchas, pero no me da el tiempo para más.
N <- 5000

options(dplyr.summarise.inform = FALSE)
prueba29n <- replicate(N, simulaciones(preds_almerienses))
resultados_sims <- data.frame(partido = unlist(c(prueba[1,])), escanos = unlist(c(prueba[2,])),
                              sim = rep(1:N, unlist(c(lapply(prueba[1,], length)))))

resultados_sims %>% group_by(partido) %>% summarise(min = min(escanos), max = max(escanos),
                                                    sims_aparece = n()) %>%
  mutate(min = ifelse(sims_aparece != N, 0, min))

intconf_almeriense <- sqrt(pro_almeriense_corr[nrow(pro_almeriense_corr), 15:27]/100*
                                  (1-pro_almeriense_corr[nrow(pro_almeriense_corr), 15:27]/100))/
  sqrt(pro_almeriense_corr[nrow(pro_almeriense_corr), 2:14])
names(intconf_almeriense)[which(names(intconf_almeriense) == "aa")] <- "AA"
names(intconf_almeriense)[which(names(intconf_almeriense) == "salf")] <- "SALF"
intconf_almeriense <- 100*unlist(c(intconf_almeriense))[ultima_estim_alm$variable]
intconf_almeriense[length(intconf_almeriense)] <- 0
names(intconf_almeriense)[length(intconf_almeriense)] <- "otros"

actual_almeriense <- matrix(c(ultima_estim_alm$valor,
                              intconf_almeriense), nrow = 2, byrow = T)

colnames(actual_almeriense) <- ultima_estim_alm$variable

options(dplyr.summarise.inform = FALSE)
tic()
prueba <- replicate(N, simulaciones(actual_almeriense[,-ncol(actual_almeriense)]))
toc()
resultados_sims <- data.frame(partido = unlist(c(prueba[1,])), escanos = unlist(c(prueba[2,])),
                              sim = rep(1:N, unlist(c(lapply(prueba[1,], length)))))

resultados_sims %>% group_by(partido) %>% summarise(min = min(escanos), 
                                                    p5 = quantile(escanos, probs = 0.05),
                                                    p10 = quantile(escanos, probs = 0.1),
                                                    p90 = quantile(escanos, probs = 0.9),
                                                    p95 = quantile(escanos, probs = 0.95),
                                                    max = max(escanos),
                                                    sims_aparece = n()) %>%
  mutate(min = ifelse(sims_aparece != N, 0, min),
         p5 = ifelse(sims_aparece < N-N*0.05, 0, p5),
         p10 = ifelse(sims_aparece < N-N*0.1, 0, p10),
         p90 = ifelse(sims_aparece < N-N*0.9, 0, p90),
         p95 = ifelse(sims_aparece < N-N*0.95, 0, p95))

resultados_sims %>% mutate(bloque_ppvox = ifelse(partido %in% c("pp", "vox"), "ppvox", "resto")) %>%
  group_by(sim, bloque_ppvox) %>% 
  summarise(sumabloques = sum(escanos)) %>% mutate(mayoria = ifelse(sumabloques >= 176, 1, 0)) %>% ungroup() %>%
  group_by(bloque_ppvox) %>% summarise(mayoria = sum(mayoria)/5000)


# A la americana le damos los mismos errores de estimación que a la almeriense. No deben andar muy lejos.
actual_americana <- matrix(c(ultima_estim_ame$valor,
                             intconf_almeriense/1.96), nrow = 2, byrow = T)
colnames(actual_americana) <- ultima_estim_ame$variable

prueba_ame <- replicate(N, simulaciones(actual_americana[,-ncol(actual_americana)]))

resultados_sims_ame <- data.frame(partido = unlist(c(prueba_ame[1,])), escanos = unlist(c(prueba_ame[2,])),
                              sim = rep(1:N, unlist(c(lapply(prueba_ame[1,], length)))))

resultados_sims_ame %>% group_by(partido) %>% summarise(min = min(escanos), 
                                                        p5 = quantile(escanos, probs = 0.05),
                                                        p10 = quantile(escanos, probs = 0.1),
                                                        p90 = quantile(escanos, probs = 0.9),
                                                        p95 = quantile(escanos, probs = 0.95),
                                                        max = max(escanos),
                                                    sims_aparece = n()) %>%
  mutate(min = ifelse(sims_aparece != N, 0, min),
         p5 = ifelse(sims_aparece < N-N*0.05, 0, p5),
         p10 = ifelse(sims_aparece < N-N*0.1, 0, p10))

resultados_sims_ame %>% mutate(bloque_ppvox = ifelse(partido %in% c("pp", "vox"), "ppvox", "resto")) %>%
  group_by(sim, bloque_ppvox) %>% 
  summarise(sumabloques = sum(escanos)) %>% mutate(mayoria = ifelse(sumabloques >= 176, 1, 0)) %>% ungroup() %>%
  group_by(bloque_ppvox) %>% summarise(mayoria = sum(mayoria))
