Sys.setlocale("LC_CTYPE","English_United States.utf8")
library(dplyr)
library(ggplot2)
library(openxlsx)
pdf("tmp/pruebas_colab/revision_sebastian_B/grafico.pdf")
base_antropologia <- read.xlsx("encuesta/entrega_estudiantes/encuesta-antropologia-2026-estudiantes.xlsx")

glimpse(base_antropologia)

# Casos: 123
# Variables: 104

table(base_antropologia$pi_06)

# Desarrolle la limpieza siguiendo el ejemplo.
base_antropologia <- base_antropologia %>%
  mutate(
    relaciones_limpias = stringi::stri_trans_general(pi_06, "Latin-ASCII"),
    relaciones_limpias = tolower(relaciones_limpias),
    relaciones_limpias = gsub(" ", "_", relaciones_limpias)
  )

# Comprobación proporcionada, sin puntaje adicional.
table(base_antropologia$relaciones_limpias)

# Desarrolle su respuesta siguiendo el ejemplo.

base_antropologia <- base_antropologia %>%
  mutate(relaciones_prueba = case_when(
    relaciones_limpias %in% c("de_acuerdo", "muy_de_acuerdo") ~ "Acuerdo",
    relaciones_limpias == "ni_de_acuerdo_ni_en_desacuerdo" ~ "Neutral",
    relaciones_limpias %in% c("en_desacuerdo", "muy_en_desacuerdo") ~ "Desacuerdo",
    TRUE ~ NA_character_
  ))

# Comprobación proporcionada, sin puntaje adicional.
table(base_antropologia$relaciones_prueba)

# Desarrolle su respuesta siguiendo el ejemplo.


f_afirmacion <- base_antropologia %>%
  filter(!is.na(relaciones_prueba)) %>%
  count(relaciones_prueba) %>%
  mutate(Porcentaje = round(n / sum(n) * 100, 2)) %>%
  arrange(desc(Porcentaje)) %>%
  rename(Frecuencia = n)
f_afirmacion

# Desarrolle su respuesta siguiendo el ejemplo.

ggplot(f_afirmacion, aes(x = reorder(relaciones_prueba, -Porcentaje), y = Porcentaje)) +
  geom_col(fill = "#228866") +
  theme_minimal() +
  labs(x = "Categorías", y = "Porcentaje", title = "He generado relaciones significativas con personas dentro de la universidad", caption = "Encuesta de estudiantes de Antropología, Universidad Alberto Hurtado, 2026")

base_antropologia <- base_antropologia %>%
  mutate(ansiedad_prueba = case_when(
    mt_05 %in% c(4, 5) ~ "Ansiedad alta",
    mt_05 %in% c(1, 2, 3) ~ "Ansiedad baja o intermedia",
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
  filter(!is.na(ansiedad_prueba), !is.na(edad_prueba)) %>%
  select(ansiedad_prueba, edad_prueba) %>%
  table(.)

tabla_porcentajes <- tabla_freq %>%
  addmargins(margin = 2) %>%  # columna Total, solo para mostrar porcentajes
  prop.table(margin = 2) %>%
  round(4) * 100
tabla_porcentajes

# H0: No hay relación entre nivel de ansiedad y edad
# H1: Hay relación entre nviel de ansiedad y edad

tabla_freq

esperadas <- chisq.test(tabla_freq, correct = FALSE)$expected
esperadas

# Prueba elegida:Chi cuadrado
# Justificación: Más de 5 casos en esperadas

# Desarrolle su respuesta siguiendo el ejemplo.

resultado <- chisq.test(tabla_freq, correct = FALSE)
resultado

# Valor p:  0.8
# Decisión sobre H0: Acepto la nula, rechazo la alternativa
# Interpretación: No hay evidencia significativa para aceptar la hipotesis alternativas
dev.off()
stopifnot(nrow(base_antropologia)==123,sum(tabla_freq)==118,abs(resultado$p.value-0.8017462)<1e-6)
cat("REVISION_B_VALIDADA\n")