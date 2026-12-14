Sys.setlocale("LC_CTYPE","English_United States.utf8")
library(dplyr)
library(ggplot2)
library(openxlsx)
pdf("tmp/pruebas_colab/revision_sebastian/grafico.pdf")
base_antropologia <- read.xlsx("encuesta/entrega_estudiantes/encuesta-antropologia-2026-estudiantes.xlsx")


glimpse(base_antropologia)

# Casos: 123
# Variables: 104

table(base_antropologia$pi_05)

# Desarrolle la limpieza siguiendo el ejemplo.

base_antropologia <- base_antropologia %>%
  mutate(
    pertenencia_limpia = stringi::stri_trans_general(pi_05, "Latin-ASCII"),
    pertenencia_limpia = tolower(pertenencia_limpia),
    pertenencia_limpia = gsub(" ", "_", pertenencia_limpia)
  )

# Comprobación proporcionada, sin puntaje adicional.
table(base_antropologia$pertenencia_limpia)

# Desarrolle su respuesta siguiendo el ejemplo.
base_antropologia <- base_antropologia %>%
  mutate(pertenencia_prueba = case_when(
    pertenencia_limpia %in% c("de_acuerdo", "muy_de_acuerdo") ~ "Acuerdo",
    pertenencia_limpia == "ni_de_acuerdo_ni_en_desacuerdo" ~ "Neutral",
    pertenencia_limpia %in% c("en_desacuerdo", "muy_en_desacuerdo") ~ "Desacuerdo",
    TRUE ~ NA_character_
  ))

# Comprobación proporcionada, sin puntaje adicional.
table(base_antropologia$pertenencia_prueba)

# Desarrolle su respuesta siguiendo el ejemplo.

f_afirmacion <- base_antropologia %>%
  filter(!is.na(pertenencia_prueba)) %>%
  count(pertenencia_prueba) %>%
  mutate(Porcentaje = round(n / sum(n) * 100, 2)) %>%
  arrange(desc(Porcentaje)) %>%
  rename(Frecuencia = n)
f_afirmacion

# Desarrolle su respuesta siguiendo el ejemplo.

ggplot(f_afirmacion, aes(x = reorder(pertenencia_prueba, -Porcentaje), y = Porcentaje)) +
  geom_col(fill = "#4477AA") +
  theme_minimal() +
  labs(x = "Categorías", y = "Porcentaje", title = "Me siento parte de la comunidad de la Universidad Alberto Hurtado", caption = "Encuesta de estudiantes de Antropología, Universidad Alberto Hurtado, 2026")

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

# Desarrolle su respuesta siguiendo el ejemplo.

tabla_freq <- base_antropologia %>%
  filter(!is.na(comodidad_prueba), !is.na(edad_prueba)) %>%
  select(comodidad_prueba, edad_prueba) %>%
  table(.)

tabla_porcentajes <- tabla_freq %>%
  addmargins(margin = 2) %>%  # columna Total, solo para mostrar porcentajes
  prop.table(margin = 2) %>%
  round(4) * 100
tabla_porcentajes

# H0: _____
# H1: _____

tabla_freq

esperadas <- chisq.test(tabla_freq, correct = FALSE)$expected
esperadas

# Prueba elegida: Chi cuadrado
# Justificación: los valores esperados son mayores que 5

# Desarrolle su respuesta siguiendo el ejemplo.
resultado <- chisq.test(tabla_freq, correct = FALSE)
resultado

# Valor p: 0.37
# Decisión sobre H0: Se acepta hipótesis nula y rechaza alternativa
# Interpretación: No hay evidencia suficiente para señalar que el nivel de comodidad al participar en espacios universitarios se relacionen con los grupos de edad
dev.off()
stopifnot(nrow(base_antropologia)==123, sum(tabla_freq)==118,abs(resultado$p.value-0.3685764)<1e-6)
cat("RESOLUCION_EJECUTADA_CORRECTAMENTE\n")