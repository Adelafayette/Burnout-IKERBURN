#ANÁLISIS ESTADÍSTICO

library(dplyr)
library(tidyr)
library(purrr)
library(readxl)
library(stringr)
library(stringi)
library(broom)
library(openxlsx)


datostodos <- read.csv("C:/Users/apujo/Desktop/Burnout OMC/20250719/Encuesta Burnout base definitiva.csv", stringsAsFactors=TRUE)

#Modificar fusionados para que se desfusionen

# Vector con las posiciones reales
pos_fusionadas <- c(131, 169, 197, 470, 581, 589, 616, 878, 909, 1005, 1116, 1118, 1254)

# Vector con las especialidades correctas en el orden correspondiente
especialidades_correctas <- c(
  "Dermatología Médico-Quirúrgica y Venereología",  # 131
  "Endocrinología y Nutrición",                     # 169
  "Endocrinología y Nutrición",                     # 197
  "Dermatología Médico-Quirúrgica y Venereología",  # 470
  "Endocrinología y Nutrición",                     # 581
  "Endocrinología y Nutrición",                     # 589
  "Endocrinología y Nutrición",                     # 616
  "Dermatología Médico-Quirúrgica y Venereología",  # 878
  "Endocrinología y Nutrición",                     # 909
  "Endocrinología y Nutrición",                     # 1005
  "Endocrinología y Nutrición",                     # 1116
  "Endocrinología y Nutrición",                     # 1118
  "Endocrinología y Nutrición"                      # 1254
)

# Asegurarse de que la variable sea carácter (no factor)
datostodos$BloqueA.Especialidad <- as.character(datostodos$BloqueA.Especialidad)

# Sustituir en orden
datostodos$BloqueA.Especialidad[pos_fusionadas] <- especialidades_correctas

#Quitar los que estaban fuera de plazo o que iniciaron las residencia en 2025
datostodos <- datostodos %>%
  mutate(Fecha = as.Date(Fecha, format = "%m/%d/%Y")) %>% # Ajusta formato si necesario
  filter(Fecha >= as.Date("2025-05-19")) %>% 
  filter(BloqueA.InicioResidencia != 2025)



#Crear nuevas variables
provincia_a_ccaa<- c("Alicante/Alacant"="Comunitat Valenciana",
                     "Almeria" = "Andalucía", 
                     "Araba" = "País Vasco",
                     "Avila" = "Castilla y León",
                     "Baleares" = "Balears, Illes",
                     "Caceres" = "Extremadura",
                     "Cadiz" = "Andalucía",
                     "Castellon" = "Comunitat Valenciana",
                     "Cordoba" = "Andalucía",
                     "Malaga" = "Andalucía",
                     "Palmas" = "Canarias", "Palmas, Las"="Canarias",
                     "santa cruz de tenerife" = "Canarias",
                     "Jaen" = "Andalucía",
                     "Leon" = "Castilla y León",
                     "Valencia" = "Comunitat Valenciana",
                     "Almería" = "Andalucía", "Cádiz" = "Andalucía", "Córdoba" = "Andalucía", "Granada" = "Andalucía",
                     "Huelva" = "Andalucía", "Jaén" = "Andalucía", "Málaga" = "Andalucía", "Sevilla" = "Andalucía",
                     "Huesca" = "Aragón", "Teruel" = "Aragón", "Zaragoza" = "Aragón",
                     "Asturias" = "Asturias, Principado de",
                     "Baleares, Illes" = "Balears, Illes",
                     "Palmas, Las" = "Canarias", "Santa cruz de Tenerife" = "Canarias",
                     "Cantabria" = "Cantabria",
                     "Ávila" = "Castilla y León", "Burgos" = "Castilla y León", "León" = "Castilla y León",
                     "Palencia" = "Castilla y León", "Salamanca" = "Castilla y León", "Segovia" = "Castilla y León",
                     "Soria" = "Castilla y León", "Valladolid" = "Castilla y León", "Zamora" = "Castilla y León",
                     "Albacete" = "Castilla - La Mancha", "Ciudad Real" = "Castilla - La Mancha", 
                     "Cuenca" = "Castilla - La Mancha", "Guadalajara" = "Castilla - La Mancha", 
                     "Toledo" = "Castilla - La Mancha",
                     "Barcelona" = "Cataluña", "Girona" = "Cataluña", "Lleida" = "Cataluña", "Tarragona" = "Cataluña",
                     "Alicante" = "Comunitat Valenciana", "Castellón/Castelló" = "Comunitat Valenciana", "Valencia/València" = "Comunitat Valenciana",
                     "Badajoz" = "Extremadura", "Cáceres" = "Extremadura",
                     "Coruña, A" = "Galicia", "Lugo" = "Galicia", "Ourense" = "Galicia", "Pontevedra" = "Galicia",
                     "Madrid" = "Madrid, Comunidad de",
                     "Murcia" = "Murcia, Región de",
                     "Navarra" = "Navarra, Comunidad Foral de",
                     "Araba/Álava" = "País Vasco", "Gipuzkoa" = "País Vasco", "Bizkaia" = "País Vasco",
                     "La Rioja" = "Rioja, La",
                     "Ceuta" = "Ceuta",
                     "Melilla" = "Melilla"
)


datostodos <- datostodos %>% 
  mutate(CCAA = recode(`BloqueA.ProvinciaReside`, !!!provincia_a_ccaa))%>%
  mutate(
    # Bloque C. Afectación de otras esferas
    #Aspectos del sueño
    SuenoAfectado = ifelse(BloqueC.Sueno > 3, 1, 0),
    InsomnioConciliacion = str_detect(`BloqueC.AspectoSueno`, "Insomnio de conciliación"),
    InsomnioMantenimiento = str_detect(`BloqueC.AspectoSueno`, "Insomnio de mantenimiento"),
    Pesadillas = str_detect(`BloqueC.AspectoSueno`, "Pesadillas"),
    Hipersomnia = str_detect(`BloqueC.AspectoSueno`, "Hipersomnia"),
    ParalisisSueno = str_detect(`BloqueC.AspectoSueno`, "Parálisis del sueño"),
    SuenoOtros = str_detect(`BloqueC.AspectoSueno`, "Otros"),
    
    # Deseo sexual
    DeseoSexualAfectado = ifelse(BloqueC.DeseoSexual > 3, 1, 0),
    Disminucionlibido = str_detect(`BloqueC.AspectoDeseoSexual`, "Disminución de líbido"),
    Hipersexualidad = str_detect(`BloqueC.AspectoDeseoSexual`, "Hipersexualidad"),
    Impotencia = str_detect(`BloqueC.AspectoDeseoSexual`, "Impotencia"),
    SexualOtros = str_detect(`BloqueC.AspectoDeseoSexual`, "Otros"),
    
    # Alimentación
    AlimentacionAfectado = ifelse(BloqueC.Alimentacion > 3, 1, 0),
    Anorexia = str_detect(`BloqueC.AspectoAlimentacion`, "Anorexia"),
    Hiperfagia = str_detect(`BloqueC.AspectoAlimentacion`, "Hiperfagia"),
    Comidabasura = str_detect(`BloqueC.AspectoAlimentacion`, "Consumo de "),
    AlimentacionOtros = str_detect(`BloqueC.AspectoAlimentacion`, "Otros"),
    
    # Sustancias recreativas
    Psicofarmacossino = str_detect(`BloqueC.Psicofarmacos`, regex("Sí", ignore_case = TRUE)),
    PsicofarmacosAfectado = ifelse(BloqueC.AspectoPsicofarmacos > 3, 1, 0),
    Alcohol = str_detect(`BloqueC.SustanciaRecreativa`, regex("alcohol", ignore_case = TRUE)),
    Tabaco = str_detect(`BloqueC.SustanciaRecreativa`, regex("tabaco", ignore_case = TRUE)),
    Drogas = str_detect(`BloqueC.SustanciaRecreativa`, regex("drogas", ignore_case = TRUE)),
    SustanciasRecreativasAfectado = ifelse(BloqueC.AspectoSustanciaRecreativa > 3, 1, 0),
    
    # Relaciones personales
    RelacionesAfectado = ifelse(BloqueC.Relaciones > 3, 1, 0),
    Familiares = str_detect(`BloqueC.AspectoRelaciones`, "Familiares"),
    Sociales = str_detect(`BloqueC.AspectoRelaciones`, "Sociales"),
    Pareja = str_detect(`BloqueC.AspectoRelaciones`, "Pareja"),
    
    #Dinero
    UsoDineroAfectado = ifelse(BloqueC.UsoDinero > 3, 1, 0),
    
    #Bloque D. Calidad de vida autopercibida
    CalidadVidaAfectada = ifelse(BloqueD.CalidadVida > 3, 1, 0),
    
    #Bloque E.Incapacidad laboral temporal (IT)
    ITsino = ifelse(BloqueE.IT == "Sí", 1, 0),
    ITporAgotamientoPsicosino = ifelse(BloqueE.ITAgotamiento == "No, no considero que ninguna de mis bajas haya sido precipitada por un agotamiento psicológicos", 0, 1),
    ITprolongarbajasino = ifelse(BloqueE.ITProlongarBaja == "Sí", 1, 0),
    
    #Bloque F. Mecanismo de afrontamiento. 
    #¿Ha utilizado alguno de los siguientes recursos para sobrellevar su situación laboral?
    Psicologica = str_detect(`BloqueF.Recursos`, "Consulta psicológica"),
    Psiquia = str_detect(`BloqueF.Recursos`, "Consulta psiquiátrica"),
    Relajacion = str_detect(`BloqueF.Recursos`, "Técnicas de relajación"),
    Gruposapoyo = str_detect(`BloqueF.Recursos`, "Grupos de apoyo"),
    Compartirexperiencias = str_detect(`BloqueF.Recursos`, "Compartir experiencias con compañeros"),
    Ejercicio = str_detect(`BloqueF.Recursos`, "Ejercicio físico"),
    Dietamassalud = str_detect(`BloqueF.Recursos`, "más saludable"),
    Dietamenossalud = str_detect(`BloqueF.Recursos`, "menos saludable"),
    Medicacion = str_detect(`BloqueF.Recursos`, "Toma de medicación"),
    Sustancias = str_detect(`BloqueF.Recursos`, "Consumo de sustancias"),
    Juego = str_detect(`BloqueF.Recursos`, "Juego"),
    Compras = str_detect(`BloqueF.Recursos`, "compra de objetos"),
    RecursosOtros = str_detect(`BloqueF.Recursos`, "Otros"),
    #Bloque G. Riesgos psicosociales
    BloqueG.RiesgosPsicosociales2cat = ifelse(BloqueG.RiesgosPsicosociales == "Sí", 1, 0),
    ResiSiNo = ifelse(BloqueA.TipoContrato=="MIR", "MIR", "FEA"),
    ResiSiNo = factor(ResiSiNo),
  ) %>%
  # Convertimos de TRUE/FALSE a 1/0
  mutate(across(
    InsomnioConciliacion:RecursosOtros,
    ~ replace_na(., FALSE) |> as.integer()
  )) %>% 
  mutate(
    # Burnout1D: al menos uno es "Sí"
    Burnout1D = if_else(
      `BloqueB.FactorAE.Bool` == "Sí" |
        `BloqueB.FactorRP.Bool` == "Sí" |
        `BloqueB.FactorD.Bool` == "Sí", 1, 0
    ),
    
    # Burnout2D: cualquier combinación de dos "Sí"
    Burnout2D = if_else(
      (`BloqueB.FactorAE.Bool` == "Sí" & `BloqueB.FactorRP.Bool` == "Sí") |
        (`BloqueB.FactorAE.Bool` == "Sí" & `BloqueB.FactorD.Bool` == "Sí") |
        (`BloqueB.FactorRP.Bool` == "Sí" & `BloqueB.FactorD.Bool` == "Sí"), 1, 0
    ),
    
    # Burnout3D: los tres son "Sí"
    Burnout3D = if_else(
      `BloqueB.FactorAE.Bool` == "Sí" &
        `BloqueB.FactorRP.Bool` == "Sí" &
        `BloqueB.FactorD.Bool` == "Sí", 1, 0
    )
  )


#Especialidades agrupadas

# 1. Eliminar acentos
datostodos <- datostodos %>%
  mutate(
    Especialidad_limpia = stri_trans_general(`BloqueA.Especialidad`, "Latin-ASCII")
  )

# 2. Reasignar grupos sobre nombres sin acento
datostodos <- datostodos %>%
  mutate(
    Especialidad3cat = case_when(
      Especialidad_limpia %in% c(
        "Alergologia", "Anestesiologia y Reanimacion", "Aparato Digestivo",
        "Cardiologia", "Endocrinologia y Nutricion", "Farmacologia Clinica",
        "Geriatria", "Hematologia y Hemoterapia", "Medicina del Trabajo",
        "Medicina Familiar y Comunitaria", "Medicina Fisica y Rehabilitacion",
        "Medicina Intensiva", "Medicina Interna", "Medicina Legal y Forense",
        "Medicina Preventiva y Salud Publica", "Nefrologia", "Neumologia",
        "Neurofisiologia Clinica", "Neurologia", "Oncologia Medica",
        "Oncologia Radioterapica", "Psicologia Clinica", "Psiquiatria",
        "Pediatria y sus Areas Especificas", "Reumatologia"
      ) ~ "Clínico-Asistenciales",
      
      Especialidad_limpia %in% c(
        "Angiologia y Cirugia Vascular", "Cirugia Cardiovascular",
        "Cirugia General y del Aparato Digestivo", "Cirugia Oral y Maxilofacial",
        "Cirugia Ortopedica y Traumatologia", "Cirugia Pediatrica",
        "Cirugia Plastica, Estetica y Reparadora", "Cirugia Toracica",
        "Dermatologia Medico-Quirurgica y Venereologia", "Neurocirugia",
        "Obstetricia y Ginecologia", "Oftalmologia", "Otorrinolaringologia",
        "Urologia"
      ) ~ "Quirúrgicas y Médico-Quirúrgicas",
      
      Especialidad_limpia %in% c(
        "Analisis Clinicos", "Anatomia Patologica", "Bioquimica Clinica",
        "Farmacia Hospitalaria", "Inmunologia", "Medicina Nuclear",
        "Microbiologia y Parasitologia", "Radiofarmacia", "Radiodiagnostico",
        "Radiofisica Hospitalaria"
      ) ~ "Apoyo Diagnóstico y Terapéutico",
      
      TRUE ~ NA_character_
    )
  )



################################################################################
################################################################################
################################################################################
################################################################################
################################################################################
################################################################################
################################################################################
#Tabla 1. Datos demográficos de la muestra

library(dplyr)
library(janitor)
library(openxlsx)


# --- Edad (media y DE) ---
edad_tab <- datostodos %>%
  summarise(
    Variable = "Edad",
    `N (%) o Media (DE)` = sprintf("%.1f (%.1f)", mean(`BloqueA.Edad`, na.rm = TRUE), sd(`BloqueA.Edad`, na.rm = TRUE))
  )

# --- Género ---
genero_tab <- datostodos %>%
  tabyl(`BloqueA.Genero`) %>%
  mutate(Variable = ifelse(row_number() == 1, "Género", ""),
         `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
         Variable = paste0(Variable, ifelse(Variable == "", "", ""), "  ", `BloqueA.Genero`)) %>%
  select(Variable, `N (%) o Media (DE)`)

# --- Año de inicio de residencia ---
anio_tab <- datostodos %>%
  tabyl(`BloqueA.InicioResidencia`) %>%
  mutate(Variable = ifelse(row_number() == 1, "Año de inicio de residencia", ""),
         `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
         Variable = paste0(Variable, "  ", `BloqueA.InicioResidencia`)) %>%
  select(Variable, `N (%) o Media (DE)`)

# --- Especialidad ---
esp_tab <- datostodos %>%
  tabyl(`BloqueA.SegundaEspecialidad`) %>%
  arrange(desc(n)) %>%
  mutate(
    Etiqueta = case_when(
      `BloqueA.SegundaEspecialidad` == "No" ~ "Primera especialidad",
      `BloqueA.SegundaEspecialidad` == "Sí" ~ "Segunda especialidad",
      TRUE ~ as.character(`BloqueA.SegundaEspecialidad`)
    ),
    Variable = ifelse(row_number() == 1, "Especialidad", ""),
    `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
    Variable = paste0(Variable, "  ", Etiqueta)
  ) %>%
  select(Variable, `N (%) o Media (DE)`)

# --- Tipo de Especialidad ---

tipoesp_tab <- datostodos %>%
  tabyl(Especialidad3cat) %>%
  arrange(desc(n)) %>%
  mutate(Variable = ifelse(row_number() == 1, "Tipo de especialidad", ""),
    `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
    Variable = paste0(Variable, "  ", Especialidad3cat)
  ) %>%
  select(Variable, `N (%) o Media (DE)`)

# --- Ejercicio principal ---
ej_tab <- datostodos %>%
  tabyl(`BloqueA.EjercicioPrincipal`) %>%
  mutate(`BloqueA.EjercicioPrincipal` = factor(
    `BloqueA.EjercicioPrincipal`,
    levels = c("Público", "Privado", "Mixto"))
  ) %>%
  arrange(`BloqueA.EjercicioPrincipal`) %>%  # respeta el orden de los niveles
  mutate(
    Variable = ifelse(row_number() == 1, "Ejercicio principal", ""),
    `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
    Variable = paste0(Variable, "  ", `BloqueA.EjercicioPrincipal`)
  ) %>%
  select(Variable, `N (%) o Media (DE)`)


# --- Ámbito ---
ambito_tab <- datostodos %>%
  mutate(
    Ambito_rec = case_when(
      `BloqueA.AmbitoActuacionPrincipal` == "Atención Primaria" ~ "Atención Primaria",
      `BloqueA.AmbitoActuacionPrincipal` == "Hospitalaria" ~ "Hospitalaria",
      TRUE ~ "Otros"
    )
  ) %>%
  tabyl(Ambito_rec) %>%
  mutate(
    Ambito_rec = factor(Ambito_rec, 
                        levels = c("Atención Primaria", "Hospitalaria", "Otros"))
  ) %>%
  arrange(desc(n)) %>%
  mutate(
    Variable = ifelse(row_number() == 1, "Ámbito", ""),
    `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
    Variable = paste0(Variable, "  ", Ambito_rec)
  ) %>%
  select(Variable, `N (%) o Media (DE)`)

# --- Tipo de contrato ---
contrato_tab <- datostodos %>%
  tabyl(`BloqueA.TipoContrato`) %>%
  mutate(`BloqueA.TipoContrato` = factor(
    `BloqueA.TipoContrato`,
    levels = c("MIR", "≤ 1 año", "> 1 año (sin plaza)", "Fijo/con plaza", "Sin contrato en la actualidad"))
  ) %>%
  arrange(`BloqueA.TipoContrato`) %>%  # respeta el orden de los niveles
  mutate(Variable = ifelse(row_number() == 1, "Tipo de contrato", ""),
         `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
         Variable = paste0(Variable, "  ", `BloqueA.TipoContrato`)) %>%
  select(Variable, `N (%) o Media (DE)`)

# --- Guardias 24 horas ---
guardias_tab <- datostodos %>%
  tabyl(`BloqueA.Guardias`) %>%
  arrange(desc(n)) %>%
  mutate(Variable = ifelse(row_number() == 1, "Guardias 24 horas", ""),
         `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
         Variable = paste0(Variable, "  ", `BloqueA.Guardias`)) %>%
  select(Variable, `N (%) o Media (DE)`)


# --- Guardias último mes ---

datostodos <- datostodos %>% 
  filter(`BloqueA.Guardias` == "Sí") %>% 
  mutate(
    GuardiasMesAnterior3cat = case_when(
      BloqueA.GuardiasMesAnterior <= 5 ~ "Hasta 5",
      BloqueA.GuardiasMesAnterior > 5  ~ "Más de 5",
      is.na(BloqueA.GuardiasMesAnterior) ~ "No hace guardias"))


guardiasmeseanterior_tab <- datostodos %>%
  tabyl(`GuardiasMesAnterior3cat`) %>%
  arrange(desc(n)) %>%
  mutate(Variable = ifelse(row_number() == 1, "Número de guardias mes anterior*", ""),
         `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
         Variable = paste0(Variable, "  ", `GuardiasMesAnterior3cat`)) %>%
  select(Variable, `N (%) o Media (DE)`)

# --- Guardias libradas último mes ---

datostodos <- datostodos %>% 
  mutate(
    GuardiasMesAnteriorLibra3cat = case_when(
      is.na(BloqueA.GuardiasMesAnterior) | BloqueA.GuardiasMesAnterior == 0 ~ "No hace guardias",
      is.na(BloqueA.Guardias_Libranza) ~ NA_character_,
      BloqueA.Guardias_Libranza / 5 == 0 ~ "Ninguna",
      BloqueA.Guardias_Libranza / 5 == 1 ~ "Todas",
      BloqueA.Guardias_Libranza / 5 < 1 ~ "Alguna",
      TRUE ~ NA_character_
    ),
    GuardiasMesAnteriorLibra3cat = factor(
      GuardiasMesAnteriorLibra3cat,
      levels = c("Ninguna", "Alguna", "Todas")
    )
  )

guardiaslibradasultimomes_tab <- datostodos %>%
  filter(`BloqueA.Guardias` == "Sí") %>% 
  filter(!is.na(GuardiasMesAnteriorLibra3cat)) %>%
  tabyl(GuardiasMesAnteriorLibra3cat) %>%
  mutate(
    Variable = ifelse(row_number() == 1, "Guardias libradas mes anterior*", ""),
    `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
    Variable = paste0(Variable, "  ", GuardiasMesAnteriorLibra3cat)
  ) %>%
  select(Variable, `N (%) o Media (DE)`)


guardiaslibradasultimomes_tab


# --- Libranza guardias sábado* ---
libranza_tab <- datostodos %>%
  filter(`BloqueA.Guardias` == "Sí") %>%
  mutate(`BloqueA.GuardiasSabado` = trimws(`BloqueA.GuardiasSabado`)) %>%  # quita espacios sobrantes
  filter(`BloqueA.GuardiasSabado` != "") %>%  # elimina los blancos
  tabyl(`BloqueA.GuardiasSabado`) %>%
  arrange(desc(n)) %>%
  mutate(
    Variable = ifelse(row_number() == 1, "En su última guardia de sábado, ¿ha descansado el lunes inmediatamente posterior*", ""),
    `N (%) o Media (DE)` = paste0(n, " (", round(100*percent,1), ")"),
    Variable = paste0(Variable, "  ", `BloqueA.GuardiasSabado`)
  ) %>%
  select(Variable, `N (%) o Media (DE)`)


# --- Unir todo ---
tabla2 <- bind_rows(
  edad_tab,
  genero_tab,
  anio_tab,
  esp_tab,
  tipoesp_tab,
  ej_tab,
  ambito_tab,
  contrato_tab,
  guardias_tab,
  guardiasmeseanterior_tab,
  guardiaslibradasultimomes_tab,
  libranza_tab
)

tabla2

# Exportar a Excel
setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")
write.xlsx(tabla2, "Tabla2.DatosDemograficos.xlsx", rowNames = FALSE)

################################################################################
################################################################################
################################################################################

#Tabla 2. Prevalencia Burnout con IC95%

# Crear un vector con los nombres de las variables
vars <- c("Burnout1D", "Burnout2D", "Burnout3D", 
          "BloqueB.FactorAE.Bool", "BloqueB.FactorD.Bool", "BloqueB.FactorRP.Bool")

# Inicializar un data.frame para guardar resultados
resultadosburnout <- data.frame(
  Variable = character(),
  `Casos/Total` = integer(),
  Prevalencia = numeric(),
  stringsAsFactors = FALSE
)

# Bucle para cada variable
for (var in vars) {
  datos <- datostodos[[var]]
  n1 <- sum(datos == 1 | datos=="Sí", na.rm = TRUE)      # número de casos
  n  <- sum(!is.na(datos))                 # total sin NA
  prop <- n1 / n
  se <- sqrt(prop * (1 - prop) / n)
  ic_inf <- (prop - 1.96 * se) * 100
  ic_sup <- (prop + 1.96 * se) * 100
  
  # Añadir fila a la tabla
  resultadosburnout <- rbind(resultadosburnout, data.frame(
    Variable = var,
    `Casos/Total` = paste0(n1, "/", n),
    Prevalencia = paste0(round(prop * 100, 2), "% [", round(ic_inf, 2), "%-", round(ic_sup, 2), "%]")
  ))
}

resultadosburnout$Variable <- dplyr::recode(resultadosburnout$Variable,
                                            "Burnout1D" = "Burnout 1D",
                                            "Burnout2D" = "Burnout 2D",
                                            "Burnout3D" = "Burnout 3D",
                                            "BloqueB.FactorAE.Bool" = "Alto AE",
                                            "BloqueB.FactorD.Bool" = "Alto D",
                                            "BloqueB.FactorRP.Bool" = "Bajo RP")
print(resultadosburnout)

# Crear un libro de Excel y añadir hoja
wb <- createWorkbook()
addWorksheet(wb, "Prevalencia_Burnout")

# Escribir la tabla
writeData(wb, sheet = "Prevalencia_Burnout", x = resultadosburnout)

# Guardar archivo
saveWorkbook(wb, file = "C:/Users/apujo/Desktop/Burnout OMC/20250719/Tabla3.Resultadosburnout.xlsx", overwrite = TRUE)



################################################################################
################################################################################
################################################################################
###############################################################################
###############################################################################
###############################################################################
###############################################################################
###############################################################################
###############################################################################

#Tabla 3. Sólo univariante

# --- Tabla 3. ASOCIACIONES CON BURNOUT: ANÁLISIS UNIVARIANTE. PREVALENCE RATIOS ---

# 1. Filtrado y recodificación
datostodos_filtrado <- datostodos %>%
  mutate(
    ResiSiNo = ifelse(BloqueA.TipoContrato=="MIR", "MIR", "FEA"),
    Ambito3cat = ifelse(BloqueA.AmbitoActuacionPrincipal=="Atención Primaria", "Atención Primaria",
                        ifelse(BloqueA.AmbitoActuacionPrincipal=="Hospitalaria","Hospitalaria","Otros"))
  ) %>%
  mutate(
    Burnout_bin = ifelse(BloqueB.Burnout == "Sí", 1, 0),
    Genero_bin = factor(BloqueA.Genero, levels = c("Hombre", "Mujer", "No binario")),
    Especialidad3catf = factor(Especialidad3cat, levels = c("Clínico-Asistenciales", "Quirúrgicas y Médico-Quirúrgicas", "Apoyo Diagnóstico y Terapéutico")),
    Ambito3catf = factor(Ambito3cat),
    ResiSiNof = factor(ResiSiNo),
    EjercicioPrincipal = factor(BloqueA.EjercicioPrincipal, levels = c("Privado", "Público", "Mixto")),
    LugarResidencia = factor(BloqueA.LugarResidenciaFormacion, levels = c(
      "Vivía en el lugar donde realizo/he realizado la residencia antes de iniciarla",
      "Me desplacé para realizar mi residencia."
    )),
    BloqueA.TipoContrato = factor(BloqueA.TipoContrato, levels = c("MIR", "≤ 1 año", "> 1 año (sin plaza)", "Fijo/con plaza", "Sin contrato en la actualidad")),
    GuardiasMesAnterior3cat = case_when(
        BloqueA.GuardiasMesAnterior <= 5 ~ "Hasta 5",
        BloqueA.GuardiasMesAnterior > 5  ~ "Más de 5",
        is.na(BloqueA.GuardiasMesAnterior) ~ "No hace guardias"),
    GuardiasMesAnterior3cat = factor(GuardiasMesAnterior3cat, levels = c("No hace guardias", "Hasta 5", "Más de 5")),
    GuardiasMesAnteriorLibra3cat = case_when(
        is.na(BloqueA.Guardias_Libranza) ~ "No hace guardias",
        BloqueA.Guardias_Libranza / 5 == 0 ~ "Ninguna",
        BloqueA.Guardias_Libranza / 5 == 1 ~ "Todas",
        BloqueA.Guardias_Libranza / 5 < 1 ~ "Alguna",
        TRUE ~ NA_character_),
      GuardiasMesAnteriorLibra3cat = factor(GuardiasMesAnteriorLibra3cat, levels = c("No hace guardias", "Todas", "Alguna", "Ninguna")),
    BloqueA.GuardiasSabado = case_when(
      BloqueA.GuardiasSabado == "Sí" ~ "Sí",
      BloqueA.GuardiasSabado == "No" ~ "No",
      BloqueA.GuardiasSabado == "" ~ "No hace guardias",
      is.na(BloqueA.GuardiasSabado) ~ "No hace guardias",
      TRUE ~ NA_character_),
    BloqueA.GuardiasSabado = factor(BloqueA.GuardiasSabado, levels = c("No hace guardias", "Sí", "No")),
    )

# 2. Función prevalencia con casos/total y IC95%
prevalencia_cat <- function(var){
  datostodos_filtrado %>%
    group_by(!!sym(var)) %>%
    summarise(
      n = n(),
      casos = sum(Burnout_bin),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    mutate(
      prop_obj = list(prop.test(casos, n, correct = FALSE)),
      CasosTotal = sprintf("%d/%d", casos, n),
      Prevalencia = sprintf("%.2f%% [%.2f%%–%.2f%%]",
                            100 * prop_obj$estimate,
                            100 * prop_obj$conf.int[1],
                            100 * prop_obj$conf.int[2])
    ) %>%
    select(-prop_obj) %>%
    mutate(term = as.character(!!sym(var))) %>%
    ungroup()
}

# 3. Función PR univariante
calcular_PR_uni <- function(var){
  fmla <- as.formula(paste("Burnout_bin ~", var))
  mod <- glm(fmla, data = datostodos_filtrado, family = poisson(link = "log"))
  tidy(mod, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term != "(Intercept)") %>%
    mutate(
      PR_cruda = sprintf("%.2f (%.2f–%.2f)", estimate, conf.low, conf.high),
      p_cruda = sprintf("%.3f", p.value),
      term_clean = gsub(paste0(var), "", term)
    ) %>%
    select(term_clean, PR_cruda, p_cruda)
}

# 4. Variables y nombres de bloques
variables <- c("Genero_bin", "Especialidad3catf", "Ambito3catf", "ResiSiNof",
               "BloqueA.TipoContrato", "EjercicioPrincipal", "LugarResidencia",
               "GuardiasMesAnterior3cat", "GuardiasMesAnteriorLibra3cat", "BloqueA.GuardiasSabado")

bloques_nombre <- c("Género", "Tipo de especialidad", "Ámbito", "Categoría profesional",
                    "Tipo de contrato", "Ejercicio principal", "Lugar residencia",
                    "Número de guardias el mes anterior", "Guardias libradas el mes anterior",
                    "En su última guardia de sábado, ¿ha descansado el lunes inmediatamente posterior?")

tabla_list <- list()

# 5. Generar tabla final univariante
for(i in seq_along(variables)){
  var <- variables[i]
  bloque <- bloques_nombre[i]
  
  prev <- prevalencia_cat(var)
  pr <- calcular_PR_uni(var)
  
  df <- prev %>%
    left_join(pr, by = c("term" = "term_clean")) %>%
    mutate(
      Variable = term,
      PR_cruda = ifelse(row_number()==1, "ref.", PR_cruda),
      p_cruda = ifelse(row_number()==1, "", p_cruda)
    ) %>%
    select(Variable, CasosTotal, Prevalencia, `PR cruda (IC95%)` = PR_cruda, `p cruda` = p_cruda)
  
  tabla_list[[i]] <- bind_rows(
    tibble(Variable = bloque, CasosTotal = "", Prevalencia = "", `PR cruda (IC95%)` = "", `p cruda` = ""),
    df
  )
}

tabla_final <- bind_rows(tabla_list)

tabla_final

# 6. Exportar a Excel
setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")
write.xlsx(tabla_final, "Tabla4.Burnout_univariante.xlsx", overwrite = TRUE)


################################################################################
#Tabla 3.1 Género

#Ver si tienen más DP, RP, o CE hombres y mujeres

library(dplyr)
library(broom)
library(sandwich)
library(lmtest)
library(openxlsx)

# --- 1. Preparación de datos ---
datos_genero <- datostodos %>%
  filter(BloqueA.Genero %in% c("Hombre", "Mujer")) %>%
  mutate(
    Genero = factor(BloqueA.Genero, levels = c("Hombre", "Mujer")),
    AE = ifelse(BloqueB.FactorAE.Bool == "Sí", 1, 0),
    DP = ifelse(BloqueB.FactorD.Bool == "Sí", 1, 0),
    RP = ifelse(BloqueB.FactorRP.Bool == "Sí", 1, 0)
  )

# --- 2. Función para tabla descriptiva + PR ---
resumen_factor <- function(var, nombre_factor){
  
  # Modelo Poisson con enlace log
  fmla <- as.formula(paste(var, "~ Genero"))
  mod <- glm(fmla, data = datos_genero, family = poisson(link = "log"))
  
  # Varianza robusta
  robust_se <- sqrt(diag(sandwich(mod)))
  est <- coef(mod)
  z_vals <- est / robust_se
  p_vals <- 2 * pnorm(abs(z_vals), lower.tail = FALSE)
  
  # Estimaciones de PR
  PR <- exp(est)
  IC_low <- exp(est - 1.96 * robust_se)
  IC_high <- exp(est + 1.96 * robust_se)
  
  # PR de mujeres respecto a hombres
  pr_mujer <- sprintf("%.2f (%.2f–%.2f)", PR[2], IC_low[2], IC_high[2])
  p_mujer <- sprintf("%.3f", p_vals[2])
  
  # Tabla descriptiva + IC95% de prevalencia
  tab <- datos_genero %>%
    group_by(Genero) %>%
    summarise(
      Casos = sum(.data[[var]] == 1, na.rm = TRUE),
      Total = n(),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    mutate(
      prop_obj = list(prop.test(Casos, Total, correct = FALSE)),
      prev = 100 * prop_obj$estimate,
      low = 100 * prop_obj$conf.int[1],
      high = 100 * prop_obj$conf.int[2],
      Prevalencia = sprintf("%.2f%% [%.2f%%–%.2f%%]", prev, low, high),
      CasosTotal = sprintf("%d/%d", Casos, Total)
    ) %>%
    ungroup() %>%
    mutate(
      Variable = nombre_factor,
      `PR cruda (IC95%)` = ifelse(Genero == "Hombre", "ref.", pr_mujer),
      p = ifelse(Genero == "Hombre", "", p_mujer)
    ) %>%
    select(Variable, Genero, CasosTotal, Prevalencia, `PR cruda (IC95%)`, p)
  
  tab
}

# --- 3. Aplicar a los tres factores ---
tabla_AE <- resumen_factor("AE", "Cansancio emocional (AE)")
tabla_DP <- resumen_factor("DP", "Despersonalización (DP)")
tabla_RP <- resumen_factor("RP", "Realización personal (RP)")

# --- 4. Combinar ---
tabla_final <- bind_rows(tabla_AE, tabla_DP, tabla_RP)

tabla_final

# --- 5. Exportar ---
write.xlsx(tabla_final, "Tabla 4.1 Burnout por dimensión y género.xlsx", overwrite = TRUE)

################################################################################
#Tabla 3.2 MIR VS NO MIR GUARDIAS


#Guardias vs MIR/FEA vs Burnout
library(dplyr)
library(broom)
library(sandwich)
library(lmtest)
library(openxlsx)

# --- 1. Función para generar tabla de un grupo (MIR o FEA) ---
resumen_factor <- function(data, var, nombre_grupo){
  
  # Modelo Poisson con enlace log
  fmla <- as.formula(paste(var, "~ BloqueA.Guardias"))
  mod <- glm(fmla, data = data, family = poisson(link = "log"))
  
  # Varianza robusta
  robust_se <- sqrt(diag(sandwich(mod)))
  est <- coef(mod)
  z_vals <- est / robust_se
  p_vals <- 2 * pnorm(abs(z_vals), lower.tail = FALSE)
  
  # Estimaciones de PR
  PR <- exp(est)
  IC_low <- exp(est - 1.96 * robust_se)
  IC_high <- exp(est + 1.96 * robust_se)
  
  # PR de los que hacen guardias respecto a los que no las hacen
  pr_guardia <- sprintf("%.2f (%.2f–%.2f)", PR[2], IC_low[2], IC_high[2])
  p_guardia <- sprintf("%.3f", p_vals[2])
  
  # Tabla descriptiva + IC95% de prevalencia
  tab <- data %>%
    group_by(BloqueA.Guardias) %>%
    summarise(
      Casos = sum(.data[[var]] == 1, na.rm = TRUE),
      Total = n(),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    mutate(
      prop_obj = list(prop.test(Casos, Total, correct = FALSE)),
      prev = 100 * prop_obj$estimate,
      low = 100 * prop_obj$conf.int[1],
      high = 100 * prop_obj$conf.int[2],
      Prevalencia = sprintf("%.2f%% [%.2f%%–%.2f%%]", prev, low, high),
      CasosTotal = sprintf("%d/%d", Casos, Total)
    ) %>%
    ungroup() %>%
    mutate(
      Grupo = nombre_grupo,
      `PR cruda (IC95%)` = ifelse(BloqueA.Guardias == "No", "ref.", pr_guardia),
      p = ifelse(BloqueA.Guardias == "No", "", p_guardia)
    ) %>%
    select(Grupo, BloqueA.Guardias, CasosTotal, Prevalencia, `PR cruda (IC95%)`, p)
  
  tab
}

# --- 2. Aplicar a cada grupo ---
tabla_MIR <- datostodos %>% filter(ResiSiNo == "MIR") %>% resumen_factor("Burnout3D", "MIR")
tabla_FEA <- datostodos %>% filter(ResiSiNo == "FEA") %>% resumen_factor("Burnout3D", "FEA")

# --- 3. Combinar ---
tabla_final <- bind_rows(tabla_MIR, tabla_FEA)

tabla_final


# --- 5. Exportar ---
write.xlsx(tabla_final, "Tabla 4.2 Burnout según MIR y guardias.xlsx", overwrite = TRUE)

################################################################################
################################################################################
################################################################################
################################################################################

#Tabla 4. CONSECUENCIAS BURNOUT
library(dplyr)
library(stringr)


# --- Crear diccionario vacío ---
dicc_vars <- data.frame(
  var = character(0),
  etiqueta = character(0),
  grupo = character(0),
  stringsAsFactors = FALSE
)

# --- Función para añadir una variable al diccionario ---
add_var <- function(var_name, etiqueta, grupo_name){
  new_row <- data.frame(
    var = var_name,
    etiqueta = etiqueta,
    grupo = grupo_name,
    stringsAsFactors = FALSE
  )
  assign("dicc_vars", rbind(dicc_vars, new_row), envir = .GlobalEnv)
}

# --- Ejemplo de uso: ir añadiendo variables ---
add_var("SuenoAfectado", "¿Con qué frecuencia afecta su trabajo a su sueño?*", "Sueño")
add_var("InsomnioConciliacion", "Insomnio de conciliación", "Sueño")
add_var("InsomnioMantenimiento", "Insomnio de mantenimiento", "Sueño")
add_var("Pesadillas", "Pesadillas", "Sueño")
add_var("Hipersomnia", "Hipersomnia", "Sueño")
add_var("SuenoOtros", "Otros aspectos del sueño", "Sueño")

add_var("DeseoSexualAfectado", "¿Con qué frecuencia afecta su trabajo a su deseo sexual?*", "Sexualidad")
add_var("Disminucionlibido", "Disminución de la libido", "Sexualidad")
add_var("Hipersexualidad", "Hipersexualidad", "Sexualidad")
add_var("Impotencia", "Impotencia", "Sexualidad")
add_var("SexualOtros", "Otros aspectos del deseo sexual", "Sexualidad")

add_var("AlimentacionAfectado", "¿Con qué frecuencia afecta su trabajo a su alimentación?*", "Alimentación")
add_var("Anorexia", "Anorexia", "Alimentación")
add_var("Hiperfagia", "Hiperfagia", "Alimentación")
add_var("Comidabasura", "Consumo de comida basura", "Alimentación")
add_var("AlimentacionOtros", "Otros aspectos de la alimentación", "Alimentación")

add_var("Psicofarmacossino", "Consume psicofármacos", "Psicofármacos")
add_var("PsicofarmacosAfectado", "¿Con qué frecuencia su trabajo afecta al consumo de psicofármacos?*", "Psicofármacos")

add_var("SustanciasRecreativasAfectado", "¿Con qué frecuencia su trabajo afecta al consumo de alcohol, tabaco u otras drogas?*", "Sustancias")
add_var("Alcohol", "Alcohol", "Sustancias")
add_var("Tabaco", "Tabaco", "Sustancias")
add_var("Drogas", "Otras drogas", "Sustancias")

add_var("RelacionesAfectado", "¿Con qué frecuencia afecta negativamente su trabajo a sus relaciones?*", "Relaciones")
add_var("Sociales", "Relaciones sociales", "Relaciones")
add_var("Familiares", "Relaciones familiares", "Relaciones")
add_var("Pareja", "Relaciones de pareja", "Relaciones")

add_var("UsoDineroAfectado", "¿Con qué frecuencia ha realizado un uso que considere inapropiado del dinero en relación a su trabajo?*", "Dinero")

# Bloque D. Calidad de vida autopercibida
add_var("CalidadVidaAfectada", "Calidad de vida**", "Calidad de vida")

# Bloque E. IT
add_var("ITsino", "¿Ha estado en situación de IT?", "Incapacidad laboral")
add_var("ITporAgotamientoPsicosino", "IT por agotamiento", "Incapacidad laboral")
add_var("ITprolongarbajasino", "Ha deseado prolongar alguna vez la baja con el fin de retrasar su incorporación al trabajo", "Incapacidad laboral")

# Bloque F. Mecanismos de afrontamiento
add_var("Psicologica", "Consulta psicológica", "Afrontamiento")
add_var("Psiquia", "Consulta psiquiátrica", "Afrontamiento")
add_var("Relajacion", "Técnicas de relajación (mindfulness, meditación)", "Afrontamiento")
add_var("Gruposapoyo", "Grupos de apoyo", "Afrontamiento")
add_var("Compartirexperiencias", "Compartir experiencias", "Afrontamiento")
add_var("Ejercicio", "Ejercicio físico", "Afrontamiento")
add_var("Dietamassalud", "Dieta más saludable", "Afrontamiento")
add_var("Dietamenossalud", "Dieta menos saludable", "Afrontamiento")
add_var("Medicacion", "Toma de medicación", "Afrontamiento")
add_var("Sustancias", "Consumo de sustancias (alcohol/tabaco/otras drogas)", "Afrontamiento")
add_var("Juego", "Juego (de azar/apuestas)", "Afrontamiento")
add_var("Compras", "Compras (objetos y servicios)", "Afrontamiento")
add_var("RecursosOtros", "Otros mecanismos", "Afrontamiento")

# PAIME
add_var("BloqueF.PAIMEExistencia", "Conoce el PAIME", "Programas")
add_var("BloqueF.PAIMEUso", "Ha usado el PAIME", "Programas")
add_var("BloqueF.SAPEMExistencia", "Conoce el SAPEM", "Programas")
add_var("BloqueF.SAPEMUso", "Ha usado el SAPEM", "Programas")

# PAIME
add_var("BloqueG.RiesgosPsicosociales2cat", "En su entorno laboral se ha realizado alguna evaluación de riesgos psicosociales? ", "Riesgos psicosociales")

# --- Función segura para calcular prevalencia y PR ---
resumen_var_PR <- function(var, etiqueta){
  df <- datostodos[, c("Burnout3D", var)]
  
  # --- Conversión robusta a 0/1 ---
  df[[var]] <- ifelse(df[[var]] %in% c(1, "Sí", "si", "yes", "YES", "SÍ"), 1,
                      ifelse(df[[var]] %in% c(0, "No", "no", "NO"), 0, NA))
  
  df$Burnout3D <- ifelse(df$Burnout3D %in% c(1, "Sí", "si", "yes", "YES", "SÍ"), 1,
                         ifelse(df$Burnout3D %in% c(0, "No", "no", "NO"), 0, NA))
  
  df[[var]] <- factor(df[[var]], levels = c(0,1), labels = c("No","Sí"))
  df$Burnout3D <- factor(df$Burnout3D, levels = c(0,1), labels = c("No","Sí"))
  
  # --- Crear tabla ---
  tab <- table(df[[var]], df$Burnout3D)
  
  # Guardar tabla original para test estadístico
  tab_test <- tab
  
  # Revisar si hay algún "Sí" para evitar NaN
  if(all(tab == 0) || all(rowSums(tab)==0) || all(colSums(tab)==0)){
    n_sin <- 0; pct_sin <- 0
    n_con <- 0; pct_con <- 0
    pr_val <- 1
    pr_low <- 1; pr_high <- 1
    p <- NA
  } else {
    # --- Añadir 0.5 de continuidad solo para PR/IC ---
    tab_pr <- tab
    if(any(tab_pr==0)) tab_pr <- tab_pr + 0.5
    
    a <- tab_pr["Sí","Sí"]; b <- tab_pr["Sí","No"]; c <- tab_pr["No","Sí"]; d <- tab_pr["No","No"]
    
    # Prevalencias
    p1 <- a/(a+c) # prevalencia de la variable entre burnout = Sí
    p0 <- b/(b+d) # prevalencia de la variable entre burnout = No
    pr_val <- p1/p0
    se_log <- sqrt(1/a - 1/(a+c) + 1/b - 1/(b+d))
    log_pr <- log(pr_val)
    pr_low <- exp(log_pr - 1.96*se_log)
    pr_high <- exp(log_pr + 1.96*se_log)
    
    # Números reales sin corrección para mostrar en tabla
    n_sin <- tab["Sí","No"]
    pct_sin <- 100 * n_sin / sum(tab[,"No"])
    n_con <- tab["Sí","Sí"]
    pct_con <- 100 * n_con / sum(tab[,"Sí"])
    
    # Test estadístico (chi-cuadrado o Fisher)
    if(all(dim(tab_test)==c(2,2))){
      if(all(tab_test >= 5)){
        p <- chisq.test(tab_test, correct=FALSE)$p.value
      } else {
        p <- fisher.test(tab_test)$p.value
      }
    } else { p <- NA }
  }
  
  # --- Crear fila de tabla ---
  data.frame(
    Variable = etiqueta,
    `Sin burnout\n(n=697)` = sprintf("%.0f (%.1f%%)", n_sin, pct_sin),
    `Con burnout\n(n=722)` = sprintf("%.0f (%.1f%%)", n_con, pct_con),
    `PR (IC95%)` = sprintf("%.2f (%.2f–%.2f)", pr_val, pr_low, pr_high),
    `p` = ifelse(!is.na(p), ifelse(p<0.001, "<0.001", sprintf("%.3f", p)), NA),
    stringsAsFactors = FALSE
  )
}



# --- Construcción de la tabla final por grupos ---
# Mantener el orden original de aparición de los grupos
dicc_vars$grupo <- factor(dicc_vars$grupo, levels = unique(dicc_vars$grupo))

# Construcción de la tabla final
tabla_final <- do.call(
  rbind,
  lapply(
    split(dicc_vars, dicc_vars$grupo),
    function(grupo){
      # Fila de título del grupo
      fila_grupo <- data.frame(
        Variable = unique(grupo$grupo),
        `Sin burnout\n(n=697)` = "",
        `Con burnout\n(n=722)` = "",
        `PR (IC95%)` = "",
        `p` = "",
        stringsAsFactors = FALSE
      )
      
      # Filas de variables dentro del grupo
      filas_vars <- do.call(
        rbind,
        mapply(resumen_var_PR, grupo$var, grupo$etiqueta, SIMPLIFY = FALSE)
      )
      
      rbind(fila_grupo, filas_vars)
    }
  )
)



tabla_final

# --- Exportar a Excel ---
setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")
write.xlsx(tabla_final, "Tabla5.ConsecuenciasBurnout.xlsx", overwrite = TRUE)


################################################################################
################################################################################
################################################################################

#Anexo. Burnout por especialidad
#ESPECIALIDADES

#Especialidades sin agrupar
tabla_burnout_especialidad <- datostodos %>%
  count(BloqueA.Especialidad, `BloqueB.Burnout`) %>%
  group_by(BloqueA.Especialidad) %>%
  mutate(
    Total = sum(n)
  ) %>%
  filter(`BloqueB.Burnout` == "Sí") %>%
  mutate(
    CasosBurnout = n,
    IC = map2(CasosBurnout, Total, ~{
      resultado <- prop.test(.x, .y, conf.level = 0.95)
      data.frame(
        Porcentaje = round(100 * .x / .y, 1),
        IC_inf = round(100 * resultado$conf.int[1], 1),
        IC_sup = round(100 * resultado$conf.int[2], 1)
      )
    })
  ) %>%
  unnest(IC) %>%
  mutate(
    `Casos/Total` = paste0(CasosBurnout, "/", Total),
    Resultado = paste0(Porcentaje, "% (", IC_inf, "% - ", IC_sup, "%)")
  ) %>%
  select(
    Especialidad = BloqueA.Especialidad,
    `Casos/Total`,
    Resultado
  ) %>%
  ungroup()

tabla_burnout_especialidad


# Crear un libro de Excel y añadir hoja
wb <- createWorkbook()
addWorksheet(wb, "Burnout_Especialidad")

# Escribir la tabla
writeData(wb, sheet = "Burnout_Especialidad", x = tabla_burnout_especialidad)

# Guardar archivo
saveWorkbook(wb, file = "C:/Users/apujo/Desktop/Burnout OMC/20250719/Tabla.BurnoutEspecialidad.xlsx", overwrite = TRUE)

##########################
#Especialidades sin agrupar solo las que tienen >20 respuestas

tabla_burnout_especialidad20 <- datostodos %>%
  count(BloqueA.Especialidad, `BloqueB.Burnout`) %>%
  group_by(BloqueA.Especialidad) %>%
  mutate(
    Total = sum(n)
  ) %>%
  filter(Total > 20) %>%                         # <--- Este filtro es lo nuevo
  filter(`BloqueB.Burnout` == "Sí") %>%
  mutate(
    CasosBurnout = n,
    IC = map2(CasosBurnout, Total, ~{
      resultado <- prop.test(.x, .y, conf.level = 0.95)
      data.frame(
        Porcentaje = round(100 * .x / .y, 1),
        IC_inf = round(100 * resultado$conf.int[1], 1),
        IC_sup = round(100 * resultado$conf.int[2], 1)
      )
    })
  ) %>%
  unnest(IC) %>%
  mutate(
    `Casos/Total` = paste0(CasosBurnout, "/", Total),
    Resultado = paste0(Porcentaje, "% (", IC_inf, "% - ", IC_sup, "%)")
  ) %>%
  select(
    Especialidad = BloqueA.Especialidad,
    `Casos/Total`,
    Resultado
  ) %>%
  ungroup()

tabla_burnout_especialidad20

# Cargar el workbook existente
wb <- loadWorkbook("C:/Users/apujo/Desktop/Burnout OMC/20250719/Tabla.BurnoutEspecialidad.xlsx")

# Si la hoja ya existe, eliminarla
if ("Burnout_Especialidad20" %in% names(wb)) {
  removeWorksheet(wb, "Burnout_Especialidad20")
}

# Añadir nueva hoja
addWorksheet(wb, "Burnout_Especialidad20")

# Escribir los datos
writeData(wb, sheet = "Burnout_Especialidad20", x = tabla_burnout_especialidad20)

# Guardar
saveWorkbook(wb, "C:/Users/apujo/Desktop/Burnout OMC/20250719/Tabla.BurnoutEspecialidad.xlsx", overwrite = TRUE)

#Especialidades agrupadas

# Crear niveles esperados
niveles_especialidad <- c("Clínico-Asistenciales",
                          "Quirúrgicas y Médico-Quirúrgicas",
                          "Apoyo Diagnóstico y Terapéutico")

# Totales
totales <- datostodos %>%
  filter(!is.na(Especialidad3cat)) %>%
  count(Especialidad3cat, name = "Total")

# Casos con burnout
casos_burnout <- datostodos %>%
  filter(!is.na(Especialidad3cat)) %>%
  filter(`BloqueB.Burnout` == "Sí") %>%
  count(Especialidad3cat, name = "CasosBurnout")

# Tabla final
tabla_burnout_especialidad3cat <- totales %>%
  complete(Especialidad3cat = niveles_especialidad, fill = list(Total = 0)) %>%
  left_join(casos_burnout, by = "Especialidad3cat") %>%
  mutate(
    CasosBurnout = replace_na(CasosBurnout, 0),
    IC = map2(CasosBurnout, Total, ~{
      if (.y == 0) {
        data.frame(Porcentaje = NA_real_, IC_inf = NA_real_, IC_sup = NA_real_)
      } else {
        resultado <- prop.test(.x, .y, conf.level = 0.95)
        data.frame(
          Porcentaje = round(100 * .x / .y, 1),
          IC_inf = round(100 * resultado$conf.int[1], 1),
          IC_sup = round(100 * resultado$conf.int[2], 1)
        )
      }
    })
  ) %>%
  unnest(IC) %>%
  mutate(
    Resultado = ifelse(is.na(Porcentaje), "Sin respuestas", paste0(Porcentaje, "% (", IC_inf, "% - ", IC_sup, "%)"))
  ) %>%
  select(
    Especialidad = Especialidad3cat,
    Total,
    CasosBurnout,
    Resultado
  ) %>%
  arrange(Especialidad)

tabla_burnout_especialidad3cat

library(ggplot2)


tabla_burnout_especialidad3cat <- tabla_burnout_especialidad3cat %>%
  rowwise() %>%
  mutate(
    IC = list(prop.test(CasosBurnout, Total)$conf.int),
    IC_inf = round(IC[[1]] * 100, 1),
    IC_sup = round(IC[[2]] * 100, 1)
  ) %>%
  ungroup() %>%
  select(-IC)  # opcional, para borrar la columna temporal


ggplot(tabla_burnout_especialidad3cat, aes(x = paste0(Especialidad, "\n(n=", Total, ")"), y = round(100 *  CasosBurnout/ Total, 1))) +
  geom_col(fill = "#0072B2", width = 0.6) +
  geom_errorbar(aes(ymin = IC_inf, ymax = IC_sup), width = 0.2, color = "black") +
  geom_text(aes(label = Resultado), vjust = -0.7, size = 3.5) +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Prevalencia de burnout por grupo de especialidades",
    x = "",
    y = "Porcentaje con burnout (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 20, hjust = 1),
    plot.title = element_text(face = "bold")
  )


setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")
ggsave("20250719GráficaBurnoutporEspecialidad3cat.png", width = 10, height = 8, dpi = 300, bg = "white")



#################################################################################
#################################################################################
#################################################################################
#################################################################################
#################################################################################
#################################################################################

#CÁLCULO TAMAÑO MUESTRAL

#TODA ESPAÑA

#POBLACIÓN INFINITA
# Parámetros
#Prevalencia estudio 3D Antonio: 18%
#Prevalencia piloto 3D OMC: 52.8%

p <- 0.18                # Prevalencia esperada
e <- 0.03                # Margen de error
z <- qnorm(0.975)        # Z para 95% de confianza (~1.96)

# Tamaño muestral
n0 <- (z^2 * p * (1 - p)) / (e^2)


#CON PROPORCIONALIDAD
install.packages('openxlsx')
install.packages('basictabler')

library(openxlsx)
library(basictabler)
library(dplyr)
library(readxl)

# Cargar los datos y calcular las columnas de residentes

datosplazas <- read_excel("C:/Users/apujo/Desktop/Burnout OMC/Plazas adjudicadas MIR convocatoria y CCAA.xlsx") %>% 
  mutate(
    Residentes_2021_2024 = rowSums(select(., `Año 2021`:`Año 2024`)),
    Residentes_2015_2024 = rowSums(select(., `Año 2015`:`Año 2024`))
  )

# Parámetros muestrales
p <- 0.18
e <- 0.03
z <- qnorm(0.975)

# Tamaño muestral total (población infinita)
n_total <- ceiling((z^2 * p * (1 - p)) / e^2)

# Total MIR por periodo
total_2015_2024 <- sum(datosplazas$Residentes_2015_2024)

# Muestra proporcional por comunidad
muestra_prop_2015_2024 <- ceiling((datosplazas$Residentes_2015_2024 / total_2015_2024) * n_total)

# Crear tabla con resultados
muestra_df <- datosplazas %>%
  transmute(
    Comunidad = CCAA,
    `N 2015-2024` = Residentes_2015_2024,
    `TMp 2015-2024` = muestra_prop_2015_2024
  ) %>%
  arrange(desc(`N 2015-2024`)) %>% 
  mutate(Comunidad = recode(Comunidad, 
                            "La Rioja" = "Rioja, La", 
                            "Comunidad Valenciana"="Comunitat Valenciana",
                            "Madrid"="Madrid, Comunidad de",
                            "Murcia"="Murcia, Región de",
                            "Castilla-La Mancha"="Castilla - La Mancha",
                            "Asturias"="Asturias, Principado de",
                            "Navarra"="Navarra, Comunidad Foral de",
                            "Baleares"="Balears, Illes",
                            "Administración del Estado"="Ceuta",
                            "INGESA"="Ceuta")) 

# Mostrar resultados
print(muestra_df)

#Exportar resultados en excel

tbl <- BasicTable$new()
tbl$addData(muestra_df, firstColumnAsRowHeaders=TRUE)

wb <- createWorkbook(creator = Sys.getenv("Antonio Pujol"))
addWorksheet(wb, "Data")
tbl$writeToExcelWorksheet(wb=wb, wsName="Data", 
                          topRowNumber=1, leftMostColumnNumber=1, applyStyles=FALSE)
saveWorkbook(wb, file="C:/Users/apujo/Desktop/Burnout OMC/Tabla1.TMp.xlsx", overwrite = TRUE)

# Totales para comprobación
cat("\nTamaño muestral total (2015–2024):", sum(muestra_df$`TMp 2015-2024`), "\n")

###############################################################################
###############################################################################
###############################################################################
###############################################################################
###############################################################################
###############################################################################

#MAPAS PARTICIPACIÓN


list.of.packages <- c("readxl", "dplyr", "ggplot2", "sf", "mapSpain", "ggthemes", "stringr", "forcats", "RColorBrewer")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

library(readxl)
library(dplyr)
library(ggplot2)
library(sf)
library(mapSpain)
library(ggthemes)
library(stringr)
library(forcats)
library(RColorBrewer)


#NÚMERO DE RESPUESTAS EN FUNCIÓN DEL TAMAÑO MUESTRAL POR CCAA 

# Establecer directorio de trabajo y cargar datos
setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")


datostodos <- read.csv("C:/Users/apujo/Desktop/Burnout OMC/20250719/Encuesta Burnout base definitiva.csv", stringsAsFactors=TRUE)

datostodos <- datostodos %>%
  mutate(Fecha = as.Date(Fecha, format = "%m/%d/%Y")) %>% # Ajusta formato si necesario
  filter(Fecha >= as.Date("2025-05-19")) %>% 
  filter(BloqueA.InicioResidencia != 2025)

# Crear diccionario de correspondencia entre provincias y comunidades autónomas
provincia_a_ccaa <- c("Almeria" = "Andalucía", 
                      "Araba" = "País Vasco",
                      "Avila" = "Castilla y León",
                      "Baleares" = "Balears, Illes",
                      "Caceres" = "Extremadura",
                      "Cadiz" = "Andalucía",
                      "Castellon" = "Comunitat Valenciana",
                      "Cordoba" = "Andalucía",
                      "Malaga" = "Andalucía",
                      "Palmas" = "Canarias",
                      "santa cruz de tenerife" = "Canarias",
                      "Jaen" = "Andalucía",
                      "Leon" = "Castilla y León",
                      "Valencia" = "Comunitat Valenciana",
                      "Almería" = "Andalucía", "Cádiz" = "Andalucía", "Córdoba" = "Andalucía", "Granada" = "Andalucía",
                      "Huelva" = "Andalucía", "Jaén" = "Andalucía", "Málaga" = "Andalucía", "Sevilla" = "Andalucía",
                      "Huesca" = "Aragón", "Teruel" = "Aragón", "Zaragoza" = "Aragón",
                      "Asturias" = "Asturias, Principado de",
                      "Baleares, Illes" = "Balears, Illes",
                      "Palmas, Las" = "Canarias", "Santa cruz de Tenerife" = "Canarias",
                      "Cantabria" = "Cantabria",
                      "Ávila" = "Castilla y León", "Burgos" = "Castilla y León", "León" = "Castilla y León",
                      "Palencia" = "Castilla y León", "Salamanca" = "Castilla y León", "Segovia" = "Castilla y León",
                      "Soria" = "Castilla y León", "Valladolid" = "Castilla y León", "Zamora" = "Castilla y León",
                      "Albacete" = "Castilla - La Mancha", "Ciudad Real" = "Castilla - La Mancha", 
                      "Cuenca" = "Castilla - La Mancha", "Guadalajara" = "Castilla - La Mancha", 
                      "Toledo" = "Castilla - La Mancha",
                      "Barcelona" = "Cataluña", "Girona" = "Cataluña", "Lleida" = "Cataluña", "Tarragona" = "Cataluña",
                      "Alicante" = "Comunitat Valenciana", "Castellón/Castelló" = "Comunitat Valenciana", "Valencia/València" = "Comunitat Valenciana",
                      "Badajoz" = "Extremadura", "Cáceres" = "Extremadura",
                      "Coruña, A" = "Galicia", "Lugo" = "Galicia", "Ourense" = "Galicia", "Pontevedra" = "Galicia",
                      "Madrid" = "Madrid, Comunidad de",
                      "Murcia" = "Murcia, Región de",
                      "Navarra" = "Navarra, Comunidad Foral de",
                      "Araba/Álava" = "País Vasco", "Gipuzkoa" = "País Vasco", "Bizkaia" = "País Vasco",
                      "La Rioja" = "Rioja, La",
                      "Ceuta" = "Ceuta",
                      "Melilla" = "Melilla"
)


# Crear la nueva variable de comunidad autónoma
datostodos <- datostodos %>%
  rename('ine.prov.name'=BloqueA.ProvinciaReside) 

datostodos <- datostodos %>%
  mutate(ine.ccaa.name = recode(`ine.prov.name`, !!!provincia_a_ccaa))

# Sumar el número de respuestas por comunidad autónoma
RespuestasCCAA <- datostodos %>%
  group_by(ine.ccaa.name) %>%
  summarise(Total_Respuestas = n()) %>%
  arrange(desc(Total_Respuestas)) 

#Añadir el TMp

datosplazas <- read_excel("C:/Users/apujo/Desktop/Burnout OMC/Plazas adjudicadas MIR convocatoria y CCAA.xlsx") %>% 
  mutate(
    Residentes_2015_2024 = rowSums(select(., `Año 2015`:`Año 2024`))
  )

# Parámetros muestrales
p <- 0.18
e <- 0.03
z <- qnorm(0.975)

# Tamaño muestral total (población infinita)
n_total <- ceiling((z^2 * p * (1 - p)) / e^2)

# Total MIR por periodo
total_2015_2024 <- sum(datosplazas$Residentes_2015_2024)

# Muestra proporcional por comunidad
muestra_prop_2015_2024 <- ceiling((datosplazas$Residentes_2015_2024 / total_2015_2024) * n_total)

# Crear tabla con resultados
muestra_df <- datosplazas %>%
  transmute(
    Comunidad = CCAA,
    `N 2015-2024` = Residentes_2015_2024,
    `TMp 2015-2024` = muestra_prop_2015_2024
  ) %>%
  arrange(desc(`N 2015-2024`)) %>% 
  mutate(Comunidad = recode(Comunidad, 
                            "La Rioja" = "Rioja, La", 
                            "Comunidad Valenciana"="Comunitat Valenciana",
                            "Madrid"="Madrid, Comunidad de",
                            "Murcia"="Murcia, Región de",
                            "Castilla-La Mancha"="Castilla - La Mancha",
                            "Asturias"="Asturias, Principado de",
                            "Navarra"="Navarra, Comunidad Foral de",
                            "Baleares"="Balears, Illes",
                            "Administración del Estado"="Ceuta",
                            "INGESA"="Ceuta")) %>% 
  rename(ine.ccaa.name=Comunidad)

# Descargar y preparar el mapa de comunidades autónomas
mapa_ccaa <- esp_get_ccaa()

# Unir datos al mapa
mapa_ccaa <- left_join(mapa_ccaa, RespuestasCCAA, by = 'ine.ccaa.name')
mapa_ccaa <- left_join(mapa_ccaa,muestra_df, by= 'ine.ccaa.name')


#Creamos variable participación
mapa_ccaa <- mapa_ccaa %>% 
  mutate(Participacion = 100 * Total_Respuestas / `N 2015-2024`)

# Reemplazarmapa_ccaa# Reemplazar NAs por 0 y Participación 0. ESTE ES NUESTRO DF BASE
mapa_ccaa$`N 2015-2024`[is.na(mapa_ccaa$`N 2015-2024`)] <- 0
mapa_ccaa$Participacion[is.na(mapa_ccaa$Participacion)] <- 0


# CREAMOS EL MAPA DE VERDE Y ROJO EN FUNCIÓN DE SI HA LLEGADO AL TMp POR COMUNIDAD O NO

# Mapa solo X/N
mapa_ccaa <- mapa_ccaa %>%
  filter(!is.na(Total_Respuestas) & !is.na(`TMp 2015-2024`)) %>%  # Elimina filas con NA
  mutate(Color = ifelse(Total_Respuestas >= `TMp 2015-2024`, "≥ esperado", "< esperado"),
         Etiqueta = paste0(Total_Respuestas, " / ", `TMp 2015-2024`))

ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Color), color = "white") +
  geom_sf_text(aes(label = Etiqueta), size = 3, color = "black") +
  scale_fill_manual(values = c("≥ esperado" = "darkolivegreen2", "< esperado" = "darkorange2")) +
  theme_minimal(base_size = 13) +
  labs(title = "Participación en encuesta por Comunidad Autónoma",
       subtitle = "Sobre el TMp calculado para p=0.18, d=3, IC95%",
       fill = "Nivel de participación") +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  )

setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")
ggsave("20250719ParticipacionCCAAenfuncióndeTMpXN.png", width = 10, height = 8, dpi = 300, bg = "white")


# Mapa solo X/N INGLÉS
mapa_ccaa <- mapa_ccaa %>%
  filter(!is.na(Total_Respuestas) & !is.na(`TMp 2015-2024`)) %>%  # Elimina filas con NA
  mutate(Color = ifelse(Total_Respuestas >= `TMp 2015-2024`, "≥ expected", "< expected"),
         Etiqueta = paste0(Total_Respuestas, " / ", `TMp 2015-2024`))

ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Color), color = "white") +
  geom_sf_text(aes(label = Etiqueta), size = 3, color = "black") +
  scale_fill_manual(values = c("≥ expected" = "darkolivegreen2", "< esperado" = "darkorange2")) +
  theme_minimal(base_size = 13) +
  labs(fill = "Participation") +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  )

setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")
ggsave("20250719ParticipacionCCAAenfuncióndeTMpXNinglés.png", width = 10, height = 8, dpi = 300, bg = "white")


# Mapa X/N y P
mapa_ccaa <- mapa_ccaa %>%
  filter(!is.na(Total_Respuestas) & !is.na(`TMp 2015-2024`)) %>%  # Elimina filas con NA
  mutate(
    Color = ifelse(Total_Respuestas >= `TMp 2015-2024`, "≥ esperado", "< esperado"),
    Etiqueta = paste0(Total_Respuestas, " / ", `TMp 2015-2024`, "\n",
                      round(Total_Respuestas / `TMp 2015-2024` * 100, 1), "%")
  )


ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Color), color = "white") +
  geom_sf_text(aes(label = Etiqueta), size = 3, color = "black") +
  scale_fill_manual(values = c("≥ esperado" = "darkolivegreen2", "< esperado" = "darkorange2")) +
  theme_minimal(base_size = 13) +
  labs(title = "Participación en encuesta por Comunidad Autónoma",
       subtitle = "Sobre el TMp calculado para p=0.18, d=3, IC95%",
       fill = "Nivel de participación") +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  )

setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")
ggsave("20250719ParticipacionCCAAenfuncióndeTMpXNP.png", width = 10, height = 8, dpi = 300, bg = "white")

#MAPA DE PARTICIPACIÓN EN FUNCIÓN DEL TOTAL DE POSIBLES

# Solo porcentaje
ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Participacion), color = "white") +
  geom_sf_text(aes(label = paste0(round(Participacion, 1), "%")), size = 3, color = "black") +
  scale_fill_gradientn(
    colours = brewer.pal(9, "Blues"),
    limits = c(0, max(mapa_ccaa$Participacion, na.rm = TRUE)),
    name = "% participación"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  ) +
  labs(
    title = "Porcentaje de participación por Comunidad Autónoma",
    subtitle = "Sobre el total de plazas MIR adjudicadas en el periodo 2015–2024 por Comunidad Autónoma",
    fill = "% participación"
  )

# X/N y porcentaje
mapa_ccaa <- mapa_ccaa %>%
  filter(!is.na(Total_Respuestas) & !is.na(`N 2015-2024`)) %>%  # Elimina filas con NA
  mutate(Etiqueta = paste0(Total_Respuestas, " / ", `N 2015-2024`, "\n", round(Participacion, 1), "%"))

ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Participacion), color = "white") +
  geom_sf_text(aes(label = Etiqueta), size = 3, color = "black") +
  scale_fill_gradientn(
    colours = brewer.pal(9, "Blues"),
    limits = c(0, max(mapa_ccaa$Participacion, na.rm = TRUE)),
    name = "% participación"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  ) +
  labs(
    title = "Participación por Comunidad Autónoma",
    subtitle = "Respuestas sobre el total de plazas MIR adjudicadas en el periodo 2015–2024 por Comunidad Autónoma",
    fill = "% participación"
  )

# Guardar el mapa
ggsave("20250719ParticipacionCCAA.png", width = 10, height = 8, dpi = 300, bg = "white")

# X/N y porcentaje INGLÉS

ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Participacion), color = "white") +
  geom_sf_text(aes(label = Etiqueta), size = 3, color = "black") +
  scale_fill_gradientn(
    colours = brewer.pal(9, "Blues"),
    limits = c(0, max(mapa_ccaa$Participacion, na.rm = TRUE)),
    name = "% Participation"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  ) +
  labs(fill = "% Participation"
  )

# Guardar el mapa
ggsave("20250719ParticipacionCCAAinglés.png", width = 10, height = 8, dpi = 300, bg = "white")

###############################################################################
###############################################################################
###############################################################################
###############################################################################
###############################################################################
###############################################################################


#MAPAS BURNOUT POR PROVINCIAS

datostodos <- read.csv("C:/Users/apujo/Desktop/Burnout OMC/20250719/Encuesta Burnout base definitiva.csv", stringsAsFactors=TRUE)

datostodos <- datostodos %>%
  mutate(Fecha = as.Date(Fecha, format = "%m/%d/%Y")) %>% # Ajusta formato si necesario
  filter(Fecha >= as.Date("2025-05-19")) %>% 
  filter(BloqueA.InicioResidencia != 2025)

# Paquetes necesarios
library(dplyr)
library(ggplot2)
library(sf)
library(mapSpain)
library(viridis)
library(readxl)
library(stringr)
library(tidyr)
library(sf)
library(mapSpain)
library(ggthemes)
library(stringr)
library(forcats)
library(RColorBrewer)

# Datos de provincias
provincias_mapa <- esp_get_prov()
mapa_ccaa <- esp_get_ccaa()


#Crear nuevas variables
provincia_a_ccaa<- c("Alicante/Alacant"="Comunitat Valenciana",
                     "Almeria" = "Andalucía", 
                     "Araba" = "País Vasco",
                     "Avila" = "Castilla y León",
                     "Baleares" = "Balears, Illes",
                     "Caceres" = "Extremadura",
                     "Cadiz" = "Andalucía",
                     "Castellon" = "Comunitat Valenciana",
                     "Cordoba" = "Andalucía",
                     "Malaga" = "Andalucía",
                     "Palmas" = "Canarias", "Palmas, Las" ="Canarias",
                     "santa cruz de tenerife" = "Canarias", "Santa Cruz de Tenerife"="Canarias",
                     "Jaen" = "Andalucía",
                     "Leon" = "Castilla y León",
                     "Valencia" = "Comunitat Valenciana",
                     "Almería" = "Andalucía", "Cádiz" = "Andalucía", "Córdoba" = "Andalucía", "Granada" = "Andalucía",
                     "Huelva" = "Andalucía", "Jaén" = "Andalucía", "Málaga" = "Andalucía", "Sevilla" = "Andalucía",
                     "Huesca" = "Aragón", "Teruel" = "Aragón", "Zaragoza" = "Aragón",
                     "Asturias" = "Asturias, Principado de",
                     "Baleares, Illes" = "Balears, Illes",
                     "Palmas, Las" = "Canarias", "Santa cruz de Tenerife" = "Canarias",
                     "Cantabria" = "Cantabria",
                     "Ávila" = "Castilla y León", "Burgos" = "Castilla y León", "León" = "Castilla y León",
                     "Palencia" = "Castilla y León", "Salamanca" = "Castilla y León", "Segovia" = "Castilla y León",
                     "Soria" = "Castilla y León", "Valladolid" = "Castilla y León", "Zamora" = "Castilla y León",
                     "Albacete" = "Castilla - La Mancha", "Ciudad Real" = "Castilla - La Mancha", 
                     "Cuenca" = "Castilla - La Mancha", "Guadalajara" = "Castilla - La Mancha", 
                     "Toledo" = "Castilla - La Mancha",
                     "Barcelona" = "Cataluña", "Girona" = "Cataluña", "Lleida" = "Cataluña", "Tarragona" = "Cataluña",
                     "Alicante" = "Comunitat Valenciana", "Castellón/Castelló" = "Comunitat Valenciana", "Valencia/València" = "Comunitat Valenciana",
                     "Badajoz" = "Extremadura", "Cáceres" = "Extremadura",
                     "Coruña, A" = "Galicia", "Lugo" = "Galicia", "Ourense" = "Galicia", "Pontevedra" = "Galicia",
                     "Madrid" = "Madrid, Comunidad de",
                     "Murcia" = "Murcia, Región de",
                     "Navarra" = "Navarra, Comunidad Foral de",
                     "Araba/Álava" = "País Vasco", "Gipuzkoa" = "País Vasco", "Bizkaia" = "País Vasco",
                     "La Rioja" = "Rioja, La",
                     "Ceuta" = "Ceuta",
                     "Melilla" = "Melilla"
)


datostodos <- datostodos %>% 
  mutate(BloqueA.ProvinciaReside = recode(
    BloqueA.ProvinciaReside,
    "Baleares, Illes" = "Balears, Illes",
    "Santa cruz de Tenerife" = "Santa Cruz de Tenerife"
  ))

# Calcular prevalencia por provincia o CCAA

# Para provincias
prevalencia_provincia <- datostodos %>%
  group_by(Provincia = BloqueA.ProvinciaReside) %>%
  summarise(
    Total = n(),
    CasosBurnout = sum(`BloqueB.Burnout` == "Sí", na.rm = TRUE),
    Prevalencia = CasosBurnout / Total * 100
  ) %>%
  mutate(
    Etiqueta_n = paste0(CasosBurnout, "/", Total),
    Etiqueta_pct = paste0(round(Prevalencia, 1), "%"),
    Rango = cut(Prevalencia,
                breaks = quantile(Prevalencia, probs = seq(0, 1, 0.25), na.rm = TRUE),
                include.lowest = TRUE,
                dig.lab = 4,
                right = FALSE),
    Cuartil = ntile(Prevalencia, 4)
  )

# Unir con geometría de provincias
mapa_provincias <- provincias_mapa %>%
  left_join(prevalencia_provincia, by = c("ine.prov.name" = "Provincia")) %>%
  mutate(centroide = st_centroid(geometry)) %>%
  mutate(
    lon = st_coordinates(centroide)[,1],
    lat = st_coordinates(centroide)[,2]
  )

#MAPA POR PROVINCIA X/N

ggplot(mapa_provincias) +
  geom_sf(aes(fill = Rango), color = "white") +
  scale_fill_brewer(palette = "Reds", direction = 1, name = "Cuartil") +
  geom_text(aes(x = lon, y = lat, label = Etiqueta_n), size = 3) +
  theme_minimal()+
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()  )+
  labs(
    title = "Casos de Burnout por Provincia",
    subtitle = "Etiqueta: número de casos / total respuestas",
    fill = "Cuartil de prevalencia",
    caption = "Actualización 19/07/2025"
  )


setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")
ggsave("20250719XNBurnoutProvincia.png", width = 10, height = 8, dpi = 300, bg = "white")

#MAPA POR PROVINCIA %

ggplot(mapa_provincias) +
  geom_sf(aes(fill = Rango), color = "white") +
  scale_fill_brewer(palette = "Reds", direction = 1, name = "Cuartil") +
  geom_text(aes(x = lon, y = lat, label = Etiqueta_pct), size = 3) +
  theme_minimal()+
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()  )+
  labs(
    title = "Prevalencia de Burnout por Provincia",
    subtitle = "Etiqueta: porcentaje de burnout",
    fill = "Cuartil de prevalencia",
    caption = "Actualización 19/07/2025"
  )

ggsave("20250719PBurnoutProvincia.png", width = 10, height = 8, dpi = 300, bg = "white")

###################################################################
#PARA CCCAA

# Para CCAA
prevalencia_CCAA <- datostodos %>%
  group_by(CCAA = CCAA) %>%
  summarise(
    Total = n(),
    CasosBurnout = sum(`BloqueB.Burnout` == "Sí", na.rm = TRUE),
    Prevalencia = CasosBurnout / Total * 100
  ) %>%
  mutate(
    Etiqueta_n = paste0(CasosBurnout, "/", Total),
    Etiqueta_pct = paste0(round(Prevalencia, 1), "%"),
    Etiqueta_xnp = paste0(CasosBurnout, "/", Total, "\n ", round(Prevalencia, 1), "%"),
    Rango = cut(Prevalencia,
                breaks = quantile(Prevalencia, probs = seq(0, 1, 0.25), na.rm = TRUE),
                include.lowest = TRUE,
                dig.lab = 4,
                right = FALSE),
    Cuartil = ntile(Prevalencia, 4)
  )

# Unir con geometría de CCAA
mapa_ccaa <- mapa_ccaa %>%
  left_join(prevalencia_CCAA, by = c("ine.ccaa.name" = "CCAA")) %>%
  mutate(centroide = st_centroid(geometry)) %>%
  mutate(
    lon = st_coordinates(centroide)[,1],
    lat = st_coordinates(centroide)[,2]
  )

#MAPA POR CCAA X/N

ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Rango), color = "white") +
  scale_fill_brewer(palette = "Reds", direction = 1, name = "Cuartil") +
  geom_text(aes(x = lon, y = lat, label = Etiqueta_n), size = 3) +
  theme_minimal()+
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()  )+
  labs(
    title = "Casos de Burnout por Comunidad Autónoma",
    subtitle = "Etiqueta: número de casos / total respuestas",
    fill = "Cuartil de prevalencia",
    caption = "Actualización 19/07/2025"
  )
ggsave("20250719XNBurnoutCCAA.png", width = 10, height = 8, dpi = 300, bg = "white")

#MAPA POR CCAA %

ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Rango), color = "white") +
  scale_fill_brewer(palette = "Reds", direction = 1, name = "Cuartil") +
  geom_text(aes(x = lon, y = lat, label = Etiqueta_pct), size = 3) +
  theme_minimal()+
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()  )+
  labs(
    title = "Prevalencia de Burnout por Comunidad Autónoma",
    subtitle = "Etiqueta: porcentaje de burnout",
    fill = "Cuartil de prevalencia",
    caption = "Actualización 19/07/2025"
  )
ggsave("20250719PBurnoutCCAA.png", width = 10, height = 8, dpi = 300, bg = "white")

#MAPA POR CCAA X/N y P

ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Rango), color = "white") +
  scale_fill_brewer(palette = "Reds", direction = 1, name = "Cuartil") +
  geom_text(aes(x = lon, y = lat, label = Etiqueta_xnp), size = 3) +
  theme_minimal()+
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()  )+
  labs(
    title = "Prevalencia de Burnout por Comunidad Autónoma",
    subtitle = "Número de casos / total respuestas y prevalencia",
    fill = "Cuartil de prevalencia",
    caption = "Actualización 19/07/2025"
  )
ggsave("20250719XNPBurnoutCCAA.png", width = 10, height = 8, dpi = 300, bg = "white")


#MAPA POR CCAA X/N Y P EN INGLÉS

ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Rango), color = "white") +
  scale_fill_brewer(palette = "Reds", direction = 1, name = "Quartile") +
  geom_text(aes(x = lon, y = lat, label = Etiqueta_xnp), size = 3) +
  theme_minimal()+
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank())

setwd("C:/Users/apujo/Desktop/Burnout OMC/20250719")
ggsave("20250719XNPBurnoutCCAAinglés.png", width = 10, height = 8, dpi = 300, bg = "white")


###############################################################################
###############################################################################
###############################################################################
###############################################################################
###############################################################################
###############################################################################

########################################################################################
########################################################################################
########################################################################################
########################################################################################

#PAPELERA


################################################################################
#NO HE USADO. AL FINAL HE USADO SOLO UNIVARIANTES
#Tabla 4. ASOCIACIONES CON BURNOUT: ANÁLISIS UNI Y MULTIVARIANTE. PREVALENCE RATIOS 
library(dplyr)
library(broom)
library(openxlsx)
library(sandwich)
library(lmtest)


# 1. Filtrado y recodificación
datostodos_filtrado <- datostodos %>%
  mutate(ResiSiNo = ifelse(BloqueA.TipoContrato=="MIR", "MIR", "FEA"),
         Ambito3cat = ifelse(BloqueA.AmbitoActuacionPrincipal=="Atención Primaria", "Atención Primaria", 
                             ifelse(BloqueA.AmbitoActuacionPrincipal=="Hospitalaria","Hospitalaria", "Otros")))%>% 
  filter(BloqueA.Genero %in% c("Hombre", "Mujer"),
         !is.na(BloqueB.Burnout)) %>%
  mutate(
    Burnout_bin = ifelse(BloqueB.Burnout == "Sí", 1, 0),
    Genero_bin = factor(BloqueA.Genero, levels = c("Hombre", "Mujer")),
    Especialidad3catf = factor(Especialidad3cat),
    Ambito3catf = factor(Ambito3cat),
    ResiSiNof = factor(ResiSiNo),
    EjercicioPrincipal = factor(BloqueA.EjercicioPrincipal, levels = c("Privado", "Público", "Mixto")),
    LugarResidencia = factor(BloqueA.LugarResidenciaFormacion, levels = c("Vivía en el lugar donde realizo/he realizado la residencia antes de iniciarla", "Me desplacé para realizar mi residencia.")),
    contrato4cat = factor(BloqueA.TipoContrato, levels = c("MIR", "≤ 1 año", "> 1 año (sin plaza)", "Fijo/con plaza")),
    GuardiasMesAnterior2cat = factor(GuardiasMesAnterior3cat, levels = c("Hasta 5", "Más de 5")),
    GuardiasMesAnteriorLibra3cat = factor(GuardiasMesAnteriorLibra3cat, levels = c("Ninguna", "Alguna", "Todas")))



# 2. Fdatostodos# 2. Función prevalencia
prevalencia_cat <- function(var){
  datostodos_filtrado %>%
    group_by(!!sym(var)) %>%
    summarise(
      n = n(),
      casos = sum(Burnout_bin),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    mutate(
      prop_obj = list(prop.test(casos, n, correct = FALSE)),
      prevalencia = sprintf("%.1f (%.1f–%.1f)",
                            100 * prop_obj$estimate,
                            100 * prop_obj$conf.int[1],
                            100 * prop_obj$conf.int[2])
    ) %>%
    select(-prop_obj) %>%
    mutate(term = as.character(!!sym(var))) %>%
    ungroup()
}

# 3. Función PR univariante y ajustada
calcular_aPR <- function(var, ajuste = c("Genero_bin")){
  # Modelo univariante
  fmla_uni <- as.formula(paste("Burnout_bin ~", var))
  mod_uni <- glm(fmla_uni, data = datostodos_filtrado, family = poisson(link = "log"))
  tidy_uni <- tidy(mod_uni, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term != "(Intercept)") %>%
    mutate(
      PR_cruda = sprintf("%.2f (%.2f–%.2f)", estimate, conf.low, conf.high),
      p_cruda = sprintf("%.3f", p.value),
      term_clean = gsub(paste0(var), "", term)  # quitar nombre variable
    ) %>%
    select(term_clean, PR_cruda, p_cruda)
  
  # Modelo multivariante
  fmla_multi <- as.formula(paste("Burnout_bin ~", paste(c(var, ajuste[ajuste != var]), collapse = " + ")))
  mod_multi <- glm(fmla_multi, data = datostodos_filtrado, family = poisson(link = "log"))
  robust_se <- sqrt(diag(sandwich(mod_multi)))
  est <- coef(mod_multi)
  z_vals <- est / robust_se
  p_adj <- 2 * pnorm(abs(z_vals), lower.tail = FALSE)
  tidy_multi <- tibble(
    term = names(est),
    estimate = exp(est),
    conf.low = exp(est - 1.96*robust_se),
    conf.high = exp(est + 1.96*robust_se),
    p_ajustada = p_adj) %>% 
    filter(term != "(Intercept)") %>%
    mutate(
      aPR = sprintf("%.2f (%.2f–%.2f)", estimate, conf.low, conf.high),
      term_clean = gsub(paste0(var), "", term),
      p_ajustada = sprintf("%.3f", p_ajustada)
    ) %>%
    select(term_clean, aPR, p_ajustada)
  
  # Combinar
  left_join(tidy_uni, tidy_multi, by = "term_clean")
}


# 4. Variables y nombres de bloques
variables <- c("Genero_bin", "Especialidad3catf", "Ambito3catf", "ResiSiNof", "BloqueA.TipoContrato", "EjercicioPrincipal", "LugarResidencia", "GuardiasMesAnterior2cat", "GuardiasMesAnteriorLibra3cat", "BloqueA.GuardiasSabado")
bloques_nombre <- c("Género", "Tipo de especialidad","Ámbito", "Categoría profesional", "Tipo de contrato", "Ejercicio principal", "Lugar residencia", "Número de guardias el mes anterior", "Guardias libradas el mes anterior", "En su última guardia de sábado, ¿ha descansado el lunes inmediatamente posterior")

tabla_list <- list()

for(i in seq_along(variables)){
  var <- variables[i]
  bloque <- bloques_nombre[i]
  
  prev <- prevalencia_cat(var)
  pr <- calcular_aPR(var)
  
  df <- prev %>%
    left_join(pr, by = c("term" = "term_clean")) %>%
    mutate(
      Categoria = term,
      PR_cruda = ifelse(row_number()==1, "ref.", PR_cruda),
      aPR = ifelse(row_number()==1, "ref.", aPR),
      p_ajustada = ifelse(row_number()==1, "", p_ajustada)
    ) %>%
    select(Categoria, Prevalencia = prevalencia, `PR cruda (IC95%)` = PR_cruda, `p cruda` = p_cruda, `PR ajustada (IC95%)` = aPR, `p ajustada` = p_ajustada)
  
  # Añadir fila de título del bloque
  tabla_list[[i]] <- bind_rows(tibble(Categoria = bloque, Prevalencia = "", `PR cruda (IC95%)` = "", `p cruda` = "", `PR ajustada (IC95%)` = "", `p ajustada` = ""), df)
}

# 5. Combinar todos los bloques
tabla_final <- bind_rows(tabla_list)

tabla_final


# 6. Exportar a Excel
write.xlsx(tabla_final, "Tabla4.CausasBurnout.xlsx", overwrite = TRUE)


lapply(datostodos_filtrado[, variables], function(x) table(x, useNA = "ifany"))


#POBLACIÓN FINITA
#92386 MIR 2014-2024
#43661 MIR 2021-2024


p <- 0.18                # Prevalencia esperada
e <- 0.05                # Margen de error
z <- qnorm(0.975)        # Z para 95% de confianza (~1.96)
N <- 43661

# Tamaño muestral
n1 <- (z^2 * N * p * (1 - p)) / (e^2 * (N-1) + z^2 * p * (1 - p))

#Conclusión: para una misma prevalencia, d y IC95%, da igual que consideremos una población finita o infinita.

#POR PROVINCIA

#SIN PROPORCIONALIDAD

library(dplyr)
library(readxl)

# Cargar y procesar los datos
datosplazas <- read_excel("C:/Users/apujo/Desktop/Burnout OMC/Plazas_residentes_por_convocatoria_y_CCAA.xlsx") %>% 
  select(-`Dif. 2014/15 - Plazas`,
         -`Dif. 2014/15 - %`, 
         -`Dif. 2023/24 - Plazas`,
         -`Dif. 2023/24 - %`) %>% 
  filter(CCAA != "Total plazas convocadas") %>% 
  mutate(
    Residentes_2021_2024 = rowSums(select(., `2020/21`:`2023/24`)),
    Residentes_2015_2024 = rowSums(select(., `2014/15`:`2023/24`))
  )

# Parámetros muestrales
p <- 0.18                # Prevalencia esperada
e <- 0.1                # Margen de error
z <- qnorm(0.975)        # Z para 95% de confianza
n0 <- (z^2 * p * (1 - p)) / (e^2)  # Tamaño muestral sin corrección

# Calcular tamaños muestrales corregidos para ambos periodos
tm_2021_2024 <- sapply(datosplazas$Residentes_2021_2024, function(N) {
  ceiling(n0 / (1 + ((n0 - 1) / N)))
})

tm_2015_2024 <- sapply(datosplazas$Residentes_2015_2024, function(N) {
  ceiling(n0 / (1 + ((n0 - 1) / N)))
})

# Crear tabla final
sample_df <- datosplazas %>%
  transmute(
    Comunidad = CCAA,
    `N 2021-2024` = Residentes_2021_2024,
    `TM 2021-2024` = tm_2021_2024,
    `N 2015-2024` = Residentes_2015_2024,
    `TM 2015-2024` = tm_2015_2024
  ) %>%
  arrange(desc(`N 2021-2024`))

# Mostrar tabla
print(sample_df)

# Tamaños muestrales totales
cat("\nTamaño muestral total (2021-2024):", sum(sample_df$`TM 2021-2024`))
cat("\nTamaño muestral total (2015-2024):", sum(sample_df$`TM 2015-2024`), "\n")



#DATOS AGREGADOS 20250605

#NRespuestasTotalProvincia

list.of.packages <- c("readxl", "dplyr", "ggplot2", "sf", "mapSpain", "ggthemes", "stringr", "forcats", "RColorBrewer")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

library(readxl)
library(dplyr)
library(ggplot2)
library(sf)
library(mapSpain)
library(ggthemes)
library(stringr)
library(forcats)
library(RColorBrewer)


#SINTAXIS PARA RESPUESTAS TOTAL POR PROVINCIA POR CUARTILES

# Establecer directorio de trabajo y cargar datos
setwd("C:/Users/apujo/Desktop/Burnout OMC/20250605")
datos <- read_excel("Encuesta burnout.xlsx")

#Limpiamos la base
datos <- datos[-nrow(datos), ] %>% 
  rename(ine.prov.name = `...1`)


# Hacemos cuartiles
datos <- datos %>%
  mutate(Cuartil = ntile(datos$`45813`, 4))

# Descargar y preparar el mapa de provincias
mapa_provincias <- esp_get_prov()

#Igualamos los nombres
correspondencias <- tibble::tibble(
  ine_datos = c("Almeria", "Cadiz", "Cordoba", "Granada", "Huelva", "Jaen",
                "Malaga", "Sevilla", "Avila", "Leon", "Coruña, A", 
                "Baleares", "Palmas", "santa cruz de tenerife", "La Rioja", 
                "Castellon", "Valencia", "Araba", "Rioja, La", "Lleida", 
                "Girona", "Alicante", "Bizkaia"),
  ine_mapa  = c("Almería", "Cádiz", "Córdoba", "Granada", "Huelva", "Jaén",
                "Málaga", "Sevilla", "Ávila", "León", "Coruña, A", 
                "Balears, Illes", "Palmas, Las", "Santa Cruz de Tenerife", "Rioja, La", 
                "Castellón/Castelló", "Valencia/València", "Araba/Álava", "Rioja, La", "Lleida", 
                "Girona", "Alicante/Alacant", "Bizkaia")
)

datos <- datos %>%
  left_join(correspondencias, by = c("ine.prov.name" = "ine_datos")) %>%
  mutate(ine.prov.name = coalesce(ine_mapa, ine.prov.name)) %>%
  select(-ine_mapa)


# Unir datos al mapa
mapa_datos <- left_join(mapa_provincias, datos, by = "ine.prov.name")

# Reemplazar NAs por 0 respuestas y asignar al 1º cuartil
mapa_datos$`45813`[is.na(mapa_datos$`45813`)] <- 0
mapa_datos$Cuartil[is.na(mapa_datos$Cuartil)] <- 1

#Generamos etiquetas en función de los límites del cuartil
etiquetas_cuartil <- mapa_datos %>%
  group_by(Cuartil) %>%
  summarise(Etiqueta = paste0(min(`45813`), " - ", max(`45813`), " respuestas")) %>%
  ungroup()

mapa_datos <- mapa_datos %>%
  mutate(Cuartil = factor(Cuartil,
                          levels = etiquetas_cuartil$Cuartil,
                          labels = etiquetas_cuartil$Etiqueta))  

# Crear el mapa
ggplot(mapa_datos) +
  geom_sf(aes(fill = Cuartil), color = "white") +
  geom_sf_text(aes(label = `45813`), size = 3, color = "black") +
  scale_fill_brewer(palette = "Blues", direction = 1) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()  ) +
  labs(
    title = "Número de respuestas por provincia. Actualización 05/06/2025",
    subtitle = "Médicos que iniciaron su residencia entre 2014 y 2024",
    fill = "Cuartil"
  )


# Guardar el mapa
ggsave("20250605NRespuestasTotalProvincia.png", width = 10, height = 8, dpi = 300, bg = "white")


# Descargar y preparar el mapa de provincias
mapa_provincias <- esp_get_prov()

#Igualamos los nombres
correspondencias <- tibble::tibble(
  ine_datos = c("Almeria", "Cadiz", "Cordoba", "Granada", "Huelva", "Jaen",
                "Malaga", "Sevilla", "Avila", "Leon", "Coruña, A", 
                "Baleares", "Palmas", "santa cruz de tenerife", "La Rioja", 
                "Castellon", "Valencia", "Araba", "Rioja, La", "Lleida", 
                "Girona", "Alicante", "Bizkaia"),
  ine_mapa  = c("Almería", "Cádiz", "Córdoba", "Granada", "Huelva", "Jaén",
                "Málaga", "Sevilla", "Ávila", "León", "Coruña, A", 
                "Balears, Illes", "Palmas, Las", "Santa Cruz de Tenerife", "Rioja, La", 
                "Castellón/Castelló", "Valencia/València", "Araba/Álava", "Rioja, La", "Lleida", 
                "Girona", "Alicante/Alacant", "Bizkaia")
)

datos <- datos %>%
  left_join(correspondencias, by = c("ine.prov.name" = "ine_datos")) %>%
  mutate(ine.prov.name = coalesce(ine_mapa, ine.prov.name)) %>%
  select(-ine_mapa)


# Unir datos al mapa
mapa_datos <- left_join(mapa_provincias, datos, by = "ine.prov.name")

# Reemplazar NAs por 0 respuestas y asignar al 1º cuartil
mapa_datos$`45813`[is.na(mapa_datos$`45813`)] <- 0
mapa_datos$Cuartil[is.na(mapa_datos$Cuartil)] <- 1

#Generamos etiquetas en función de los límites del cuartil
etiquetas_cuartil <- mapa_datos %>%
  group_by(Cuartil) %>%
  summarise(Etiqueta = paste0(min(`45813`), " - ", max(`45813`), " respuestas")) %>%
  ungroup()

mapa_datos <- mapa_datos %>%
  mutate(Cuartil = factor(Cuartil,
                          levels = etiquetas_cuartil$Cuartil,
                          labels = etiquetas_cuartil$Etiqueta))  

# Crear el mapa
ggplot(mapa_datos) +
  geom_sf(aes(fill = Cuartil), color = "white") +
  geom_sf_text(aes(label = `45813`), size = 3, color = "black") +
  scale_fill_brewer(palette = "Blues", direction = 1) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()  ) +
  labs(
    title = "Número de respuestas por provincia. Actualización 05/06/2025",
    subtitle = "Médicos que iniciaron su residencia entre 2014 y 2024",
    fill = "Cuartil"
  )


# Guardar el mapa
ggsave("20250605NRespuestasTotalProvincia.png", width = 10, height = 8, dpi = 300, bg = "white")



#SINTAXIS PARA RESPUESTAS TOTAL POR COMUNIDAD AUTÓNOMA

# Crear diccionario de correspondencia entre provincias y comunidades autónomas
provincia_a_ccaa <- c("Almeria" = "Andalucía", 
                      "Araba" = "País Vasco",
                      "Avila" = "Castilla y León",
                      "Baleares" = "Balears, Illes",
                      "Caceres" = "Extremadura",
                      "Cadiz" = "Andalucía",
                      "Castellon" = "Comunitat Valenciana",
                      "Cordoba" = "Andalucía",
                      "Malaga" = "Andalucía",
                      "Palmas" = "Canarias",
                      "santa cruz de tenerife" = "Canarias",
                      "Jaen" = "Andalucía",
                      "Leon" = "Castilla y León",
                      "Valencia" = "Comunitat Valenciana",
                      "Almería" = "Andalucía", "Cádiz" = "Andalucía", "Córdoba" = "Andalucía", "Granada" = "Andalucía",
                      "Huelva" = "Andalucía", "Jaén" = "Andalucía", "Málaga" = "Andalucía", "Sevilla" = "Andalucía",
                      "Huesca" = "Aragón", "Teruel" = "Aragón", "Zaragoza" = "Aragón",
                      "Asturias" = "Asturias, Principado de",
                      "Baleares, Illes" = "Balears, Illes",
                      "Palmas, Las" = "Canarias", "Santa cruz de Tenerife" = "Canarias",
                      "Cantabria" = "Cantabria",
                      "Ávila" = "Castilla y León", "Burgos" = "Castilla y León", "León" = "Castilla y León",
                      "Palencia" = "Castilla y León", "Salamanca" = "Castilla y León", "Segovia" = "Castilla y León",
                      "Soria" = "Castilla y León", "Valladolid" = "Castilla y León", "Zamora" = "Castilla y León",
                      "Albacete" = "Castilla - La Mancha", "Ciudad Real" = "Castilla - La Mancha", 
                      "Cuenca" = "Castilla - La Mancha", "Guadalajara" = "Castilla - La Mancha", 
                      "Toledo" = "Castilla - La Mancha",
                      "Barcelona" = "Cataluña", "Girona" = "Cataluña", "Lleida" = "Cataluña", "Tarragona" = "Cataluña",
                      "Alicante" = "Comunitat Valenciana", "Castellón/Castelló" = "Comunitat Valenciana", "Valencia/València" = "Comunitat Valenciana",
                      "Badajoz" = "Extremadura", "Cáceres" = "Extremadura",
                      "Coruña, A" = "Galicia", "Lugo" = "Galicia", "Ourense" = "Galicia", "Pontevedra" = "Galicia",
                      "Madrid" = "Madrid, Comunidad de",
                      "Murcia" = "Murcia, Región de",
                      "Navarra" = "Navarra, Comunidad Foral de",
                      "Araba/Álava" = "País Vasco", "Gipuzkoa" = "País Vasco", "Bizkaia" = "País Vasco",
                      "La Rioja" = "Rioja, La",
                      "Ceuta" = "Ceuta",
                      "Melilla" = "Melilla"
)


# Establecer directorio de trabajo y cargar datos
setwd("C:/Users/apujo/Desktop/Burnout OMC/20250605")
datos <- read_excel("Encuesta burnout.xlsx")

#Quitamos la última fila, que es la suma del total
datos <- datos[-nrow(datos), ] %>% 
  rename(ine.prov.name = `...1`)

# Crear la nueva variable de comunidad autónoma
datos <- datos %>%
  mutate(`ine.prov.name` = recode(`ine.prov.name`, !!!provincia_a_ccaa))

# Sumar el número de respuestas por comunidad autónoma
datos <- datos %>%
  group_by(ine.prov.name) %>%
  summarise(Total_Respuestas = sum(`45813`, na.rm = TRUE)) %>%
  arrange(desc(Total_Respuestas)) %>% 
  rename(ine.ccaa.name = ine.prov.name)

#Datos de residentes por CCAA
datosplazas <- read_excel("C:/Users/apujo/Desktop/Burnout OMC/Plazas_residentes_por_convocatoria_y_CCAA.xlsx") %>% 
  select(-`Dif. 2014/15 - Plazas`,
         -`Dif. 2014/15 - %`, 
         -`Dif. 2023/24 - Plazas`,
         -`Dif. 2023/24 - %`) %>%
  filter(CCAA != "Total plazas convocadas") %>%
  mutate(
    "N 2021-2024" = rowSums(select(., `2020/21`:`2023/24`)),
    "N 2015-2024" = rowSums(select(., `2014/15`:`2023/24`))
  ) %>% 
  rename(ine.ccaa.name = `CCAA`) %>% 
  mutate(ine.ccaa.name = recode(ine.ccaa.name, 
                                "La Rioja" = "Rioja, La", 
                                "Comunidad Valenciana"="Comunitat Valenciana",
                                "Madrid"="Madrid, Comunidad de",
                                "Murcia"="Murcia, Región de",
                                "Castilla-La Mancha"="Castilla - La Mancha",
                                "Asturias"="Asturias, Principado de",
                                "Navarra Comunidad Foral"="Navarra, Comunidad Foral de",
                                "Baleares"="Balears, Illes",
                                "Administración del Estado"="Ceuta"))


# Descargar y preparar el mapa de comunidades autónomas
mapa_ccaa <- esp_get_ccaa()

# Unir datos al mapa
mapa_ccaa <- left_join(mapa_ccaa, datos, by = 'ine.ccaa.name')
mapa_ccaa <- left_join(mapa_ccaa,datosplazas, by= 'ine.ccaa.name')

#muestra_df<- muestra_df %>% 
#  select(-"N 2021-2024", -"N 2015-2024")
mapa_ccaa <- left_join(mapa_ccaa, muestra_df, by= 'ine.ccaa.name')

#Creamos variable participación
mapa_ccaa <- mapa_ccaa %>% 
  mutate(Participacion = 100 * Total_Respuestas / `N 2015-2024`)

# Reemplazarmapa_ccaa# Reemplazar NAs por 0 y Participación 0. ESTE ES NUESTRO DF BASE
mapa_ccaa$`N 2015-2024`[is.na(mapa_ccaa$`N 2015-2024`)] <- 0
mapa_ccaa$Participacion[is.na(mapa_ccaa$Participacion)] <- 0


#MAPA DE PARTICIPACIÓN EN FUNCIÓN DEL TOTAL DE POSIBLES

ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Participacion), color = "white") +
  geom_sf_text(aes(label = paste0(round(Participacion, 1), "%")), size = 3, color = "black") +
  scale_fill_gradientn(
    colours = brewer.pal(9, "Blues"),
    limits = c(0, max(mapa_ccaa$Participacion, na.rm = TRUE)),
    name = "% participación"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  ) +
  labs(
    title = "% de participación por Comunidad Autónoma. Act 05/06/2025",
    subtitle = "Sobre el total estimado de MIR 2015–2024 por comunidad",
    fill = "% participación"
  )

# Guardar el mapa
ggsave("20250605ParticipacionCCAA.png", width = 10, height = 8, dpi = 300, bg = "white")


# CREAMOS EL MAPA DE VERDE Y ROJO EN FUNCIÓN DE SI HA LLEGADO AL TMp POR COMUNIDAD O NO

# Crear la variable que define el color según la condición
mapa_ccaa <- mapa_ccaa %>%
  mutate(Color = ifelse(Total_Respuestas >= `TMp 2015-2024`, "≥ esperado", "< esperado"),
         Etiqueta = paste0(Total_Respuestas, " / ", `TMp 2015-2024`))

# Graficar
ggplot(mapa_ccaa) +
  geom_sf(aes(fill = Color), color = "white") +
  geom_sf_text(aes(label = Etiqueta), size = 3, color = "black") +
  scale_fill_manual(values = c("≥ esperado" = "darkolivegreen2", "< esperado" = "darkorange2")) +
  theme_minimal(base_size = 13) +
  labs(title = "Participación en encuesta por Comunidad Autónoma",
       subtitle = "Sobre el TMp calculado para p=0.18, d=3, IC95%",
       fill = "Nivel de participación") +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  )

# Guardar el mapa
ggsave("20250605ParticipacionCCAAenfuncióndeTMp.png", width = 10, height = 8, dpi = 300, bg = "white")


