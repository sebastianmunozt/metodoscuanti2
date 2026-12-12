Sys.setlocale("LC_CTYPE","English_United States.utf8")
library(dplyr)
library(tidyr)
library(ggplot2)
library(openxlsx)
pdf("tmp/pruebas_colab/grafico_edad_preparada_A.pdf",width=12,height=8)
base_antropologia <- read.xlsx("tmp/pruebas_colab/base_temporal.xlsx")
base_control <- base_antropologia


glimpse(base_antropologia)

# Casos: 123
# Variables: 104

table(base_antropologia$pi_05)

base_antropologia <- base_antropologia %>%
  mutate(
    pertenencia_limpia = stringi::stri_trans_general(pi_05, "Latin-ASCII"),
    pertenencia_limpia = tolower(pertenencia_limpia),
    pertenencia_limpia = gsub(" ", "_", pertenencia_limpia)
  )

# Comprobación proporcionada, sin puntaje adicional.
table(base_antropologia$pertenencia_limpia)

base_antropologia <- base_antropologia %>%
  mutate(pertenencia_prueba = case_when(
    pertenencia_limpia %in% c("de_acuerdo", "muy_de_acuerdo") ~ "Acuerdo",
    pertenencia_limpia == "ni_de_acuerdo_ni_en_desacuerdo" ~ "Neutral",
    pertenencia_limpia %in% c("en_desacuerdo", "muy_en_desacuerdo") ~ "Desacuerdo",
    TRUE ~ NA_character_
  ))

# Comprobación proporcionada, sin puntaje adicional.
table(base_antropologia$pertenencia_prueba)

f_afirmacion <- base_antropologia %>%
  filter(!is.na(pertenencia_prueba)) %>%
  count(pertenencia_prueba) %>%
  mutate(Porcentaje = round(n / sum(n) * 100, 2)) %>%
  arrange(desc(Porcentaje)) %>%
  rename(Frecuencia = n)
f_afirmacion

ggplot(f_afirmacion, aes(x = reorder(pertenencia_prueba, -Porcentaje), y = Porcentaje)) +
  geom_col(fill = "#4477AA") +
  theme_minimal() +
  labs(x = "Respuesta", y = "Porcentaje", title = "Sentido de pertenencia a la comunidad universitaria",
       caption = "Fuente: Encuesta de estudiantes de Antropología, Universidad Alberto Hurtado, 2026.")

base_antropologia <- base_antropologia %>%
  mutate(comodidad_prueba = case_when(
    pi_04 %in% c(4, 5) ~ "Comodidad alta",
    pi_04 %in% c(1, 2, 3) ~ "Comodidad baja o intermedia",
    TRUE ~ NA_character_
  ))

base_antropologia <- base_antropologia %>%
  mutate(edad_prueba = case_when(
    edad %in% c(18, 19, 20, 21, 22, 23) ~ "18 a 23 años",
    edad %in% c(24, 25, 26, 27, 28, 29) ~ "24 a 29 años",
    TRUE ~ NA_character_
  ))

# Comprobación proporcionada, sin puntaje adicional.
table(base_antropologia$edad_prueba)

tabla_freq <- base_antropologia %>%
  filter(!is.na(comodidad_prueba), !is.na(edad_prueba)) %>%
  select(comodidad_prueba, edad_prueba) %>%
  table(.)
tabla_porcentajes <- tabla_freq %>%
  addmargins(margin = 2) %>%  # columna Total, solo para mostrar porcentajes
  prop.table(margin = 2) %>%
  round(4) * 100
tabla_porcentajes

# H0: El grupo de edad y el nivel de comodidad al participar en espacios universitarios son independientes.
# H1: existe asociación entre el grupo de edad y el nivel de comodidad al participar en espacios universitarios.

tabla_freq

esperadas <- chisq.test(tabla_freq, correct = FALSE)$expected
esperadas

# Chi-cuadrado sin corrección de Yates: todas las esperadas superan 5.
# Fisher también es una alternativa exacta válida para esta tabla 2 x 2.

resultado <- chisq.test(tabla_freq, correct = FALSE)
resultado

# Con la base entregada, el valor p supera 0,05: no se rechaza H0.
# No hay evidencia estadística suficiente de asociación al nivel de significación de 0,05.
# Esto no demuestra independencia ni permite una conclusión causal.
dev.off()

stopifnot(nrow(base_antropologia)==123,ncol(base_control)==104,
  identical(base_control,base_antropologia[,names(base_control)]),
  sum(is.na(base_antropologia$edad_prueba))==5,
  identical(dim(tabla_freq),c(2L,2L)),sum(tabla_freq)==118,
  all(esperadas>=5),all(abs(colSums(tabla_porcentajes)-100)<0.02),
  ncol(tabla_porcentajes)==3,
  abs(resultado$p.value-0.3685764)<0.000001)
writeLines(c("Versión A con edad preparada - validación local en R",
  "14,25 puntos. 123 casos originales; 118 casos válidos para el cruce.",
  "Variables originales conservadas sin cambios; 5 edades excluidas del cruce.",
  "Tabla 2 x 2 sin márgenes para la prueba; tabla porcentual con columna Total.",
  capture.output(tabla_freq),capture.output(tabla_porcentajes),capture.output(resultado)),
  "evaluaciones/prueba_individual_2026/docente/resultados_verificados_A.txt")
cat("VERSION_A_EDAD_PREPARADA_VERIFICADA",resultado$p.value,"\n")
