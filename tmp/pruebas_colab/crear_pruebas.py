from pathlib import Path
import json, copy, re, shutil

OUT=Path('evaluaciones/prueba_individual_2026')
(OUT/'docente').mkdir(parents=True,exist_ok=True)
ROOT='https://github.com/sebastianmunozt/metodoscuanti2/raw/refs/heads/main/encuesta/entrega_estudiantes/'
configs={
'A': dict(main='pi_05',mainnew='pertenencia_prueba',mainclean='pertenencia_limpia',
 pregunta='Me siento parte de la comunidad de la Universidad Alberto Hurtado.',
 title='Sentido de pertenencia a la comunidad universitaria',
 second='pi_04',secondnew='comodidad_prueba',
 pregunta2='Comodidad al participar en espacios universitarios: escala de 1 (no se siente cómodo/a) a 5 (muy cómodo/a).',
 high='Comodidad alta',low='Comodidad baja o intermedia',
 relation='el grupo de edad y el nivel de comodidad al participar en espacios universitarios',color='#4477AA'),
'B': dict(main='pi_06',mainnew='relaciones_prueba',mainclean='relaciones_limpias',
 pregunta='He generado relaciones significativas con personas dentro de la universidad.',
 title='Relaciones significativas dentro de la universidad',
 second='mt_05',secondnew='ansiedad_prueba',
 pregunta2='Intensidad de ansiedad durante los trayectos entre el hogar y la universidad en el último mes: escala de 1 (nada de ansiedad) a 5 (mucha ansiedad).',
 high='Ansiedad alta',low='Ansiedad baja o intermedia',
 relation='el grupo de edad y la intensidad de ansiedad declarada durante los trayectos',color='#228866')}

points=[.5,2,.25,.25,.25,.25,1.5,.25,2,.25,2,2,1.5,.25,1.5,.25,2,.25,1,1,.5,.5,1]
assert sum(points)==21.25

for version,cfg in configs.items():
 cells=[];solutions={}
 def md(s):cells.append(dict(cell_type='markdown',metadata={},source=s.strip().splitlines(keepends=True)))
 def task(student,solved):
  i=len(cells);cells.append(dict(cell_type='code',metadata={},source=student.strip().splitlines(keepends=True),execution_count=None,outputs=[]));solutions[i]=solved.strip()
 def provided(s):
  cells.append(dict(cell_type='code',metadata={'tags':['apoyo']},source=s.strip().splitlines(keepends=True),execution_count=None,outputs=[]))
 def model(s):return '\n\n**Ejemplo de sintaxis:**\n\n```r\n'+s.strip()+'\n```'
 m=cfg['main'];clean=cfg['mainclean'];new=cfg['mainnew'];second=cfg['second'];secondnew=cfg['secondnew']
 md(f'''# Evaluación individual II — Versión {version}
## Métodos Cuantitativos II · Antropología · Universidad Alberto Hurtado

**Fecha: 15 de diciembre de 2026**

| Puntaje total | Puntaje obtenido | Nota |
| :---: | :---: | :---: |
| 21,25 puntos | _____ / 21,25 | _____ |

**Nombre y apellido:** ______________________________________

**Observaciones de corrección:** ______________________________________

### Instrucciones

- Trabaje individualmente sobre una copia: **Archivo → Guardar una copia en Drive**. No modifique el cuaderno compartido.
- Nombre su archivo `prueba_2_{version}_nombre_apellido.ipynb`.
- El entorno de ejecución es **R**. Ejecute las celdas en orden y reemplace `_____` antes de ejecutar. Donde existe un ejemplo previo, desarrolle su código siguiendo la misma estructura.
- Las respuestas se evalúan por su corrección y coherencia. Los bloques de apoyo están identificados y no tienen puntaje adicional.
- Utilice la base depurada de estudiantes de 2026. No elimine personas ni modifique sus variables originales; cree las variables nuevas solicitadas. No sustituya sus recodificaciones por columnas ya preparadas en la base.
- Los porcentajes de contingencia deben calcularse **por columna**. Las pruebas estadísticas utilizan **frecuencias absolutas, sin totales ni porcentajes**.
- Antes de entregar, guarde el cuaderno con el código ejecutado, resultados y respuestas. Seleccione **Archivo → Descargar → Descargar .ipynb**.
- Envíe el archivo a **semunoz@uahurtado.cl** y **franroco21@gmail.com**, con asunto `Evaluación individual II — Versión {version} — Nombre y apellido`, e incluya el enlace al Colab compartido con ambos como editores. No se requiere un documento aparte.

La base y los libros de códigos son comunes a ambas versiones. El libro identifica preguntas y categorías, pero no reemplaza la resolución de los ejercicios.
''')
 md(f'''## 1. Descarga y carga de paquetes

Descargue la [base depurada de estudiantes 2026]({ROOT}encuesta-antropologia-2026-estudiantes.xlsx) y súbala al panel **Archivos** de Colab. Puede consultar el [libro de códigos PDF]({ROOT}libro-codigos-2026.pdf). **Descarga y subida: sin puntaje.**

Cargue `tidyverse`, `openxlsx` y `janitor` mediante `pacman`, instalando y abriendo primero `pacman`. **0,5 puntos.**''')
 task('''options(repos = c(CRAN = "https://cloud.r-project.org"))
install.packages("_____")
library(_____)
pacman::p_load(
  _____, # manipulación y visualización
  _____, # lectura de Excel
  _____  # limpieza y tablas
)''','''options(repos = c(CRAN = "https://cloud.r-project.org"))
install.packages("pacman")
library(pacman)
pacman::p_load(tidyverse, openxlsx, janitor)''')
 md('''## 2. Importación de la base — 2 puntos

Lea el Excel con `read.xlsx()` y guárdelo como `base_antropologia`. La carpeta de Colab es `/content`. El nombre debe coincidir exactamente con el archivo subido; evite sufijos como `(1)` o ajuste la ruta.''')
 task('base_antropologia <- _____("/content/_____")','base_antropologia <- read.xlsx("/content/encuesta-antropologia-2026-estudiantes.xlsx")')
 md('## 3. Comprobación del entorno — 0,25 puntos\n\nUtilice `ls()` para comprobar que la base está en el entorno.')
 task('_____()','ls()')
 md('## 4. Primera mirada de los datos\n\n**4.1.** Observe la base mediante `glimpse()`. **0,25 puntos.**')
 task('glimpse(_____)','glimpse(base_antropologia)')
 md('**4.2.** Indique el número de casos (**0,25 puntos**) y el número de variables (**0,25 puntos**) de la base recién importada, antes de agregar nuevas columnas.')
 task('# Casos: _____\n# Variables: _____','# Casos: 123\n# Variables: 104')
 md(f'''## 5. Limpieza de etiquetas — 1,5 puntos

La variable `{m}` corresponde a la afirmación: **«{cfg['pregunta']}»**

Observe sus categorías con `table()` (**0,25 puntos**). Después cree `{clean}` a partir de esa variable (**1,25 puntos**): quite las tildes con `stringi::stri_trans_general()`, convierta a minúsculas con `tolower()` y sustituya espacios por guiones bajos con `gsub()`. Conserve `{m}` sin cambios.

Se solicita estandarizar etiquetas para el ejercicio, no corregir errores supuestos ni volver a depurar la base.'''+model('''base <- base %>%
  mutate(
    variable_limpia = stringi::stri_trans_general(variable_original, "Latin-ASCII"),
    variable_limpia = tolower(variable_limpia),
    variable_limpia = gsub(" ", "_", variable_limpia)
  )'''))
 task('table(_____ $ _____)',f'table(base_antropologia${m})')
 task('# Desarrolle la limpieza siguiendo el ejemplo.',f'''base_antropologia <- base_antropologia %>%
  mutate(
    {clean} = stringi::stri_trans_general({m}, "Latin-ASCII"),
    {clean} = tolower({clean}),
    {clean} = gsub(" ", "_", {clean})
  )''')
 md(f'## 6. Comprobación de la limpieza — 0,25 puntos\n\nObserve `{clean}` con `table()`.')
 task('table(_____ $ _____)',f'table(base_antropologia${clean})')
 md(f'''## 7. Recodificación de la afirmación — 2 puntos

Cree `{new}` desde `{clean}`, sin sustituir la variable original:

- «De acuerdo» y «Muy de acuerdo»: **Acuerdo**.
- «Ni de acuerdo ni en desacuerdo»: **Neutral**.
- «En desacuerdo» y «Muy en desacuerdo»: **Desacuerdo**.
- Respuestas faltantes o no reconocidas: `NA_character_`.

Use las etiquetas estandarizadas que observó en la pregunta 6.'''+model('''base <- base %>%
  mutate(variable_r = case_when(
    variable_limpia %in% c("categoria_1", "categoria_2") ~ "grupo_1",
    variable_limpia == "categoria_3" ~ "grupo_2",
    variable_limpia %in% c("categoria_4", "categoria_5") ~ "grupo_3",
    TRUE ~ NA_character_
  ))'''))
 task('# Desarrolle su respuesta siguiendo el ejemplo.',f'''base_antropologia <- base_antropologia %>%
  mutate({new} = case_when(
    {clean} %in% c("de_acuerdo", "muy_de_acuerdo") ~ "Acuerdo",
    {clean} == "ni_de_acuerdo_ni_en_desacuerdo" ~ "Neutral",
    {clean} %in% c("en_desacuerdo", "muy_en_desacuerdo") ~ "Desacuerdo",
    TRUE ~ NA_character_
  ))''')
 md(f'## 8. Comprobación de la recodificación — 0,25 puntos\n\nObserve `{new}` con `table()`.')
 task('table(_____ $ _____)',f'table(base_antropologia${new})')
 md(f'''## 9. Tabla de frecuencias y porcentajes — 2 puntos

Construya `f_afirmacion` para `{new}`, excluyendo faltantes. Presente frecuencia y porcentaje, ordenados de mayor a menor porcentaje.'''+model('''f_variable <- base %>%
  filter(!is.na(variable_r)) %>%
  count(variable_r) %>%
  mutate(Porcentaje = round(n / sum(n) * 100, 2)) %>%
  arrange(desc(Porcentaje)) %>%
  rename(Frecuencia = n)
f_variable'''))
 task('# Desarrolle su respuesta siguiendo el ejemplo.',f'''f_afirmacion <- base_antropologia %>%
  filter(!is.na({new})) %>%
  count({new}) %>%
  mutate(Porcentaje = round(n / sum(n) * 100, 2)) %>%
  arrange(desc(Porcentaje)) %>%
  rename(Frecuencia = n)
f_afirmacion''')
 md(f'''## 10. Gráfico de barras — 2 puntos

Utilice `f_afirmacion`. Represente porcentajes, ordene las barras de mayor a menor y use el color `{cfg['color']}` y `theme_minimal()`. Agregue título, etiquetas y fuente: «Encuesta de estudiantes de Antropología, Universidad Alberto Hurtado, 2026».'''+model('''ggplot(tabla, aes(x = reorder(variable_r, -Porcentaje), y = Porcentaje)) +
  geom_col(fill = "color") +
  theme_minimal() +
  labs(x = "Categorías", y = "Porcentaje", title = "Título", caption = "Fuente")'''))
 task('# Desarrolle su respuesta siguiendo el ejemplo.',f'''ggplot(f_afirmacion, aes(x = reorder({new}, -Porcentaje), y = Porcentaje)) +
  geom_col(fill = "{cfg['color']}") +
  theme_minimal() +
  labs(x = "Respuesta", y = "Porcentaje", title = "{cfg['title']}",
       caption = "Fuente: Encuesta de estudiantes de Antropología, Universidad Alberto Hurtado, 2026.")''')
 md('''## 11. Gráfico de torta — 1,5 puntos

Represente la misma distribución de `f_afirmacion`, con una leyenda identificada, porcentajes, título y fuente.'''+model('''ggplot(tabla, aes(x = "", y = Porcentaje, fill = variable_r)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(Porcentaje, "%")),
            position = position_stack(vjust = 0.5)) +
  theme_void() +
  labs(fill = "Categorías", title = "Título", caption = "Fuente")'''))
 task('# Desarrolle su respuesta siguiendo el ejemplo.',f'''ggplot(f_afirmacion, aes(x = "", y = Porcentaje, fill = {new})) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(Porcentaje, "%")),
            position = position_stack(vjust = 0.5)) +
  theme_void() +
  labs(fill = "Respuesta", title = "{cfg['title']}",
       caption = "Fuente: Encuesta de estudiantes de Antropología, Universidad Alberto Hurtado, 2026.")''')
 md(f'''## 12. Segunda variable — 0,25 puntos

Observe `{second}` con `table()`. Corresponde a: **{cfg['pregunta2']}**''')
 task('table(_____ $ _____)',f'table(base_antropologia${second})')
 md(f'''## 13. Recodificación de la segunda variable — 1,5 puntos

Cree `{secondnew}` con dos categorías:

- Valores 4 y 5: **{cfg['high']}**.
- Valores 1, 2 y 3: **{cfg['low']}**.
- Datos faltantes o valores no reconocidos: `NA_character_`.

Conserve `{second}`.'''+model('''base <- base %>%
  mutate(variable_r = case_when(
    variable_original %in% c(valor_1, valor_2) ~ "grupo_1",
    variable_original %in% c(valor_3, valor_4, valor_5) ~ "grupo_2",
    TRUE ~ NA_character_
  ))'''))
 task('# Desarrolle su respuesta siguiendo el ejemplo.',f'''base_antropologia <- base_antropologia %>%
  mutate({secondnew} = case_when(
    {second} %in% c(4, 5) ~ "{cfg['high']}",
    {second} %in% c(1, 2, 3) ~ "{cfg['low']}",
    TRUE ~ NA_character_
  ))''')
 md(f'## 14. Comprobación — 0,25 puntos\n\nObserve `{secondnew}` con `table()`.')
 task('table(_____ $ _____)',f'table(base_antropologia${secondnew})')
 md('''## 15. Recodificación de edad — 2 puntos

Cree **`edad_prueba`**, sin usar la variable `edad_r` que ya trae la base:

- De 18 a 23 años: **18 a 23 años**.
- De 24 a 29 años: **24 a 29 años**.
- Las demás edades y los datos faltantes: `NA_character_`.

Use `edad` y conserve sus valores originales.'''+model('''base <- base %>%
  mutate(variable_r = case_when(
    variable_original %in% c(_____) ~ "grupo_1",
    variable_original %in% c(_____) ~ "grupo_2",
    TRUE ~ NA_character_
  ))'''))
 task('# Desarrolle su respuesta siguiendo el ejemplo.','''base_antropologia <- base_antropologia %>%
  mutate(edad_prueba = case_when(
    edad %in% c(18, 19, 20, 21, 22, 23) ~ "18 a 23 años",
    edad %in% c(24, 25, 26, 27, 28, 29) ~ "24 a 29 años",
    TRUE ~ NA_character_
  ))''')
 md('## 16. Comprobación de edad — 0,25 puntos\n\nObserve `edad_prueba` con `table()`.')
 task('table(_____ $ _____)','table(base_antropologia$edad_prueba)')
 md(f'''## 17. Tabla de contingencia — 1 punto

Construya `tabla_freq` con `{secondnew}` en las **filas** y `edad_prueba` en las **columnas**, excluyendo faltantes.

Luego construya `tabla_porcentajes` con **porcentajes por columna**, redondeados a dos decimales. La tabla porcentual debe incluir una columna **Total** y cada columna debe sumar aproximadamente 100%. Conserve `tabla_freq` sin totales: `addmargins(margin = 2)` se utiliza únicamente en la tabla de presentación.'''+model('''tabla_freq <- base %>%
  filter(!is.na(variable_filas), !is.na(variable_columnas)) %>%
  select(variable_filas, variable_columnas) %>%
  table(.)

tabla_porcentajes <- tabla_freq %>%
  addmargins(margin = 2) %>%  # columna Total, solo para mostrar porcentajes
  prop.table(margin = 2) %>%
  round(4) * 100
tabla_porcentajes'''))
 task('# Desarrolle su respuesta siguiendo el ejemplo.',f'''tabla_freq <- base_antropologia %>%
  filter(!is.na({secondnew}), !is.na(edad_prueba)) %>%
  select({secondnew}, edad_prueba) %>%
  table(.)
tabla_porcentajes <- tabla_freq %>%
  addmargins(margin = 2) %>%  # columna Total, solo para mostrar porcentajes
  prop.table(margin = 2) %>%
  round(4) * 100
tabla_porcentajes''')
 md(f'''## 18. Hipótesis — 1 punto

Formule **H0 y H1** para estudiar la asociación entre **{cfg['relation']}**. La comparación no permite demostrar causalidad.''')
 task('# H0: _____\n# H1: _____',f'''# H0: {cfg['relation'].capitalize()} son independientes.
# H1: existe asociación entre {cfg['relation']}.''')
 md('''## 19. Frecuencias observadas y esperadas

Ejecute los siguientes bloques proporcionados. **Sin puntaje adicional por ejecutarlos.** No agregue totales ni use porcentajes en las pruebas.''')
 provided('tabla_freq')
 provided('esperadas <- chisq.test(tabla_freq, correct = FALSE)$expected\nesperadas')
 md('''**Elija y justifique la prueba — 0,5 puntos.** Revise las frecuencias esperadas. Como criterio didáctico conservador, si todas son al menos 5 puede utilizar chi-cuadrado; en una tabla 2 × 2 con esperadas pequeñas puede utilizar Fisher. No elija solamente a partir del tamaño de la tabla.''')
 task('# Prueba elegida: _____\n# Justificación: _____','# Chi-cuadrado sin corrección de Yates: todas las esperadas superan 5.\n# Fisher también es una alternativa exacta válida para esta tabla 2 x 2.')
 md('''## 20. Aplicación de la prueba — 0,5 puntos

Aplique la prueba elegida sobre `tabla_freq` y guarde el resultado como `resultado`. Use una de estas sintaxis:

```r
# Chi-cuadrado
resultado <- chisq.test(tabla_frecuencias, correct = FALSE)
resultado
```

```r
# Fisher
resultado <- fisher.test(tabla_frecuencias)
resultado
```

No suprima advertencias automáticamente. Si elige otra prueba, justifique su pertinencia.''')
 task('# Desarrolle su respuesta siguiendo el ejemplo.','resultado <- chisq.test(tabla_freq, correct = FALSE)\nresultado')
 md(f'''## 21. Interpretación — 1 punto

Con **α = 0,05**, indique el valor p, si rechaza o no rechaza H0 y qué significa el resultado respecto de **{cfg['relation']}**. No rechazar H0 no prueba que sea verdadera.''')
 task('# Valor p: _____\n# Decisión sobre H0: _____\n# Interpretación: _____','# Con la base entregada, el valor p supera 0,05: no se rechaza H0.\n# No hay evidencia estadística suficiente de asociación al nivel de significación de 0,05.\n# Esto no demuestra independencia ni permite una conclusión causal.')
 md('''## Revisión antes del envío — sin puntaje adicional

Compruebe que guardó el archivo con su nombre, que sus respuestas y salidas están visibles, y que incluyó el enlace al mismo cuaderno en el correo al profesor y la ayudante. Los puntajes de cada pregunta suman **21,25**.''')
 meta={'colab':{'provenance':[]},'kernelspec':{'name':'ir','display_name':'R'},'language_info':{'name':'R'}}
 nb=dict(nbformat=4,nbformat_minor=0,metadata=meta,cells=cells)
 student=OUT/f'prueba_individual_2026_version_{version}.ipynb'
 student.write_text(json.dumps(nb,ensure_ascii=False,indent=2)+'\n',encoding='utf-8')
 teacher=copy.deepcopy(nb)
 teacher['cells'][0]['source'].insert(0,'# PAUTA DOCENTE RESUELTA — NO DISTRIBUIR\n\n')
 for i,answer in solutions.items():teacher['cells'][i]['source']=answer.splitlines(keepends=True)
 (OUT/'docente'/f'pauta_resuelta_version_{version}.ipynb').write_text(json.dumps(teacher,ensure_ascii=False,indent=2)+'\n',encoding='utf-8')
 # Validar la pauta completa con R sin instalación, descargas ni correos.
 parts=[]
 for cell in teacher['cells']:
  if cell['cell_type']!='code':continue
  body=''.join(cell['source'])
  if 'install.packages' in body:continue
  body=body.replace('/content/encuesta-antropologia-2026-estudiantes.xlsx','tmp/pruebas_colab/base_temporal.xlsx')
  parts.append(body)
 check=f'''\nstopifnot(nrow(base_antropologia)==123, sum(tabla_freq)==118,
  all(esperadas>=5), all(abs(colSums(tabla_porcentajes)-100)<0.02))
cat("VALIDADA_VERSION_{version}","N",sum(tabla_freq),"P",resultado$p.value,"\\n")
writeLines(c(capture.output(tabla_freq),capture.output(tabla_porcentajes),capture.output(resultado)),"evaluaciones/prueba_individual_2026/docente/resultados_verificados_{version}.txt")
'''
 runner='Sys.setlocale("LC_CTYPE","English_United States.utf8")\nlibrary(dplyr)\nlibrary(ggplot2)\nlibrary(tidyr)\nlibrary(openxlsx)\npdf("tmp/pruebas_colab/graficos_'+version+'.pdf",width=12,height=8)\n'+'\n\n'.join(parts)+'\ndev.off()\n'+check
 Path(f'tmp/pruebas_colab/validar_{version}.R').write_text(runner,encoding='utf-8')
 print(student.name,len(cells),'celdas')

shutil.copyfile('encuesta/entrega_estudiantes/encuesta-antropologia-2026-estudiantes.xlsx','tmp/pruebas_colab/base_temporal.xlsx')
(OUT/'docente/criterios_correccion.txt').write_text('''PAUTA DOCENTE - EVALUACIÓN INDIVIDUAL II 2026

Dos versiones equivalentes: A y B. 21,25 puntos por versión, como el ensayo.
Versión A: pertenencia universitaria (PI_05), comodidad (PI_04) y edad.
Versión B: relaciones significativas (PI_06), ansiedad en trayectos (MT_05) y edad.
En ambas, la afirmación se agrupa en acuerdo, neutral y desacuerdo; la escala
numérica se agrupa en 4-5 y 1-3; edad en 18-23 y 24-29, excluyendo otras edades.

Las funciones y estructuras corresponden al ensayo. No se exigen respuestas
múltiples, índices ni técnicas que el ensayo no incluye. Los patrones de datos
de las dos versiones son diferentes, pero la estructura y los puntajes coinciden.

Distribución de puntos:
1: 0,5; 2: 2; 3: 0,25; 4.1: 0,25; 4.2: 0,5;
5: 1,5; 6: 0,25; 7: 2; 8: 0,25; 9: 2; 10: 2; 11: 1,5;
12: 0,25; 13: 1,5; 14: 0,25; 15: 2; 16: 0,25;
17: 1; 18: 1; 19 (elección y justificación): 0,5; 20: 0,5; 21: 1.
Total: 21,25. Los bloques de apoyo no agregan puntos.

Aceptar soluciones equivalentes, siempre que respeten la consigna.
Para el cruce: segunda variable en filas y edad en columnas; margin = 2.
No aceptar porcentajes ni márgenes como entrada de chisq.test/fisher.test.
Las tablas tienen todas sus esperadas mayores que 5. Fisher también es válido
si se justifica y se interpreta su propio valor p, que será distinto al de Pearson.
Las dos soluciones con chi-cuadrado sin Yates no rechazan H0 a alfa = 0,05.
No exigir significación estadística para otorgar el puntaje.

La base incluye columnas ya recodificadas; los ejercicios exigen crear variables
con nombres nuevos. No sustituir las respuestas por esas columnas preexistentes.
Las pautas resueltas y los resultados verificados son solo para el equipo docente.
''',encoding='utf-8-sig')
