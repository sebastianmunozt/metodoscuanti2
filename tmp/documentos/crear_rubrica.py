from pathlib import Path
from docx import Document
from docx.shared import Cm, Pt, RGBColor
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.enum.table import WD_TABLE_ALIGNMENT, WD_CELL_VERTICAL_ALIGNMENT
from docx.oxml import OxmlElement
from docx.oxml.ns import qn

out = Path('evaluaciones/trabajos/trabajo_final/rubrica_trabajo_final_2026.docx')
out.parent.mkdir(parents=True, exist_ok=True)
d = Document()
sec = d.sections[0]
sec.page_width, sec.page_height = Cm(21), Cm(29.7)
sec.top_margin = sec.bottom_margin = Cm(1.9)
sec.left_margin = sec.right_margin = Cm(2)
for name in ['Normal', 'Title', 'Subtitle', 'Heading 1', 'Heading 2']:
    st = d.styles[name]
    st.font.name = 'Calibri'
    st.font.color.rgb = RGBColor(0, 0, 0)
    st.paragraph_format.space_after = Pt(6)
d.styles['Normal'].font.size = Pt(10.5)
d.styles['Normal'].paragraph_format.line_spacing = 1.08
d.styles['Title'].font.size = Pt(22)
d.styles['Heading 1'].font.size = Pt(15)
d.styles['Heading 2'].font.size = Pt(12)
for name in ['Heading 1','Heading 2']:
    d.styles[name].paragraph_format.keep_with_next = True
foot = sec.footer.paragraphs[0]
foot.alignment = WD_ALIGN_PARAGRAPH.RIGHT
foot.add_run('Métodos Cuantitativos II  |  ').font.size = Pt(8)
field = OxmlElement('w:fldSimple'); field.set(qn('w:instr'), 'PAGE'); foot._p.append(field)
d.core_properties.title = 'Trabajo final Métodos Cuantitativos II 2026'
d.core_properties.author = 'Métodos Cuantitativos II - Universidad Alberto Hurtado'

def p(text, bold=False):
    pa=d.add_paragraph(); pa.add_run(text).bold=bold; return pa
def h(text, level=1): d.add_heading(text,level)
def bullet(text): d.add_paragraph(text, 'List Bullet')
def page(): d.add_page_break()
def table(headers, rows, widths):
    t=d.add_table(rows=1, cols=len(headers)); t.alignment=WD_TABLE_ALIGNMENT.CENTER; t.autofit=False
    for c,w in zip(t.columns,widths): c.width=Cm(w)
    for c,tx,w in zip(t.rows[0].cells,headers,widths): c.text=tx;c.width=Cm(w)
    repeat=OxmlElement('w:tblHeader');t.rows[0]._tr.get_or_add_trPr().append(repeat)
    for row in rows:
        cells=t.add_row().cells
        for c,tx,w in zip(cells,row,widths): c.text=str(tx);c.width=Cm(w)
    for i,row in enumerate(t.rows):
        trpr=row._tr.get_or_add_trPr();nosplit=OxmlElement('w:cantSplit');trpr.append(nosplit)
        for j,c in enumerate(row.cells):
            c.vertical_alignment=WD_CELL_VERTICAL_ALIGNMENT.CENTER
            tcpr=c._tc.get_or_add_tcPr()
            borders=OxmlElement('w:tcBorders')
            for edge in ['top','left','bottom','right']:
                el=OxmlElement('w:'+edge);el.set(qn('w:val'),'single');el.set(qn('w:sz'),'4');el.set(qn('w:color'),'D9D9D9');borders.append(el)
            tcpr.append(borders)
            margins=OxmlElement('w:tcMar')
            for edge in ['top','left','bottom','right']:
                el=OxmlElement('w:'+edge);el.set(qn('w:w'),'90');el.set(qn('w:type'),'dxa');margins.append(el)
            tcpr.append(margins)
            if i==0:
                sh=OxmlElement('w:shd');sh.set(qn('w:fill'),'DEE8F2');tcpr.append(sh)
            for pa in c.paragraphs:
                pa.paragraph_format.space_after=Pt(3);pa.paragraph_format.space_before=Pt(2)
                pa.paragraph_format.line_spacing=1.03
                if j==len(headers)-1 and headers[-1]=='Puntos':pa.alignment=WD_ALIGN_PARAGRAPH.CENTER
                for r in pa.runs:r.font.size=Pt(10);r.bold=(i==0)
    d.add_paragraph().paragraph_format.space_after=Pt(0)
    return t

d.add_paragraph('Trabajo final', 'Title')
d.add_paragraph('Métodos Cuantitativos II 2026', 'Subtitle')
p('Carrera de Antropología · Universidad Alberto Hurtado')
p('Entrega: 17 de diciembre de 2026. Modalidad grupal.', True)
p('El trabajo consiste en un cuaderno de Google Colab con procesamiento e interpretaciones escritas y un video de presentación. No se solicita informe escrito.')
table(['Componente','Puntos'],[['Procesamiento e interpretaciones en Google Colab','60'],['Video de presentación','40'],['Total del trabajo final','100']],[14.5,2.5])
p('Las ponderaciones corresponden al trabajo final, no a toda la asignatura. La escala de exigencia para convertir el puntaje a nota está pendiente de confirmación y deberá comunicarse antes de distribuir la pauta definitiva.')
h('1 Entrega del cuaderno de Google Colab')
p('Entreguen el archivo .ipynb y su enlace compartido con el profesor y la ayudante. El cuaderno debe contener:')
for x in [
'Nombres de los integrantes y un objetivo de análisis.',
'Carga de paquetes y de la base de datos.',
'Selección de variables y explicación de las recodificaciones utilizadas.',
'Tablas descriptivas de las sociodemográficas obligatorias y de las variables del módulo asignado.',
'Al menos tres gráficos univariados de variables relevantes del módulo.',
'Tres análisis bivariados distintos vinculados con el objetivo.',
'Interpretaciones en celdas de texto, junto a sus tablas, gráficos y pruebas.',
'Síntesis final de hallazgos y limitaciones.']:bullet(x)
h('Sociodemográficas obligatorias',2)
p('Género, año de ingreso recodificado, convivencia residencial, comuna de residencia, integrantes del hogar, ingreso mensual del hogar, trabajo de la jefatura del hogar, clase social recodificada, promedio de notas e importancia de métodos cuantitativos.')
p('Los intereses profesionales se procesarán como respuesta múltiple. Las otras preguntas múltiples corresponden a los grupos cuyos módulos las incluyen.')

page();h('2 Análisis e interpretaciones exigidos')
h('Uso de la base y del código de clases',2)
p('No es necesario volver a depurar la base entregada. Deben comprender y explicar las variables derivadas que utilicen, comprobar su correspondencia con las originales y justificar cualquier transformación adicional. No se exige crear recodificaciones innecesarias.')
p('El código proporcionado en clases puede utilizarse como apoyo, adaptado a las variables del grupo y acompañado de interpretaciones propias. No se exige un índice aditivo ni gráficos de torta.')
h('Qué cuenta como análisis bivariado',2)
p('Cada análisis debe estudiar una relación o diferencia entre dos variables e incluir:')
for x in ['Pregunta de comparación e hipótesis nula y alternativa.','Tabla o resumen numérico y gráfico pertinentes.','Prueba estadística correspondiente, justificación de su elección y revisión de sus supuestos.','Resultado de la prueba e interpretación en el contexto del análisis.']:bullet(x)
p('Una tabla y un gráfico del mismo cruce constituyen un análisis, no dos. Cambiar solamente el diseño del gráfico tampoco genera otro análisis.')
p('La técnica debe corresponder a las variables y a lo trabajado en clases: por ejemplo, chi-cuadrado o Fisher para categóricas, comparación de medias para variables numéricas entre grupos o correlación entre variables numéricas. No se exige aplicar todas las pruebas.')
h('Interpretaciones escritas en el Colab',2)
for x in [
'Expliquen qué se observa y respáldenlo con cifras; no basta con repetir títulos o mostrar salidas de R.',
'Identifiquen los denominadores. En tablas de contingencia utilicen los porcentajes por columna acordados.',
'En respuestas múltiples expliquen que los porcentajes pueden sumar más de 100%.',
'En cada prueba indiquen el nivel de significación, el valor p y si rechazan o no rechazan H0.',
'Un resultado no significativo no obtiene menos puntaje. Se evalúan la pertinencia del procedimiento y su interpretación.',
'No rechazar H0 no demuestra que sea verdadera.',
'Relacionen los hallazgos con el objetivo y reconozcan los límites de la encuesta, evitando generalizaciones y afirmaciones causales injustificadas.']:bullet(x)

page();h('3 Rúbrica del Colab')
p('Puntaje máximo: 60 puntos.',True)
rows=[
('Organización y reproducibilidad','Identifica al grupo y el objetivo; organiza secciones, carga la base y ejecuta en orden sin depender de objetos creados fuera del archivo.',5),
('Selección y tratamiento de variables','Selecciona variables pertinentes; explica y comprueba recodificaciones, conserva originales y trata correctamente filtros, faltantes y múltiples cuando corresponde.',10),
('Tablas descriptivas','Presenta las sociodemográficas obligatorias y las del módulo, con frecuencias, porcentajes y denominadores correctos; distingue faltantes y casos fuera de filtro.',10),
('Gráficos univariados','Presenta al menos tres gráficos relevantes del módulo, fieles a sus tablas, con categorías de mayor a menor, etiquetas legibles, títulos, fuente y theme_minimal().',10),
('Análisis bivariados y pruebas','Presenta tres análisis distintos y pertinentes, con tablas o resúmenes, gráficos y pruebas correctas; formula hipótesis y justifica técnicas y supuestos.',15),
('Interpretaciones escritas y síntesis','Explica descriptivos y los tres análisis bivariados con cifras y denominadores; interpreta las pruebas, responde al objetivo y reconoce limitaciones.',10),
('Total','',60)]
table(['Criterio','Evidencia para el puntaje completo','Puntos'],rows,[4.1,11.5,1.4])
h('Distribución interna de los puntos',2)
for x in ['Tablas descriptivas: 5 puntos por las sociodemográficas y 5 por las del módulo.','Análisis bivariados: 5 puntos por cada uno de los tres análisis.','Interpretaciones: 4 puntos por descriptivos y síntesis; 6 por interpretar los tres análisis bivariados.']:bullet(x)
p('La construcción estadística y la interpretación se califican por separado. Una prueba bien ejecutada puede estar mal interpretada; una interpretación clara no corrige una prueba inadecuada.')

page();h('4 Video de presentación')
p('Puntaje máximo: 40 puntos. Duración: entre 8 y 10 minutos.',True)
p('Presenten el objetivo y las variables, las principales decisiones de procesamiento, al menos dos resultados descriptivos relevantes, los tres análisis bivariados con sus pruebas de hipótesis, y las conclusiones y limitaciones.')
p('Cada estudiante debe presentar una parte sustantiva: explicar una decisión, un resultado o una conclusión. Saludar o mencionar su nombre no cuenta como participación sustantiva.',True)
p('La evaluación será general y grupal, con la misma calificación para sus integrantes. Las situaciones excepcionales de participación deberán informarse al equipo docente.')
table(['Criterio','Evidencia para el puntaje completo','Puntos'],[
('Objetivo y variables','Expone un objetivo comprensible y justifica las variables seleccionadas.',5),
('Decisiones de procesamiento','Explica recodificaciones, filtros y denominadores necesarios para comprender los resultados.',5),
('Resultados e interpretación','Presenta los descriptivos seleccionados y los tres análisis bivariados; explica pruebas, resultados y conclusiones sin confundir asociación con causalidad.',15),
('Comunicación y diapositivas','Exposición ordenada y audio comprensible; diapositivas legibles con categorías, unidades, porcentajes y fuente. Explica los gráficos durante la presentación.',10),
('Duración','El video dura entre 8 y 10 minutos.',2),
('Participación del grupo','Todos presentan una parte sustantiva y la exposición funciona como un trabajo integrado.',3),
('Total','',40)],[4.1,11.5,1.4])
p('No se evaluará edición audiovisual sofisticada. La legibilidad y la explicación de los resultados tienen prioridad sobre efectos, animaciones o decoración.')

page();h('5 Asignación de puntos y registro de evaluación')
p('Para los criterios de contenido se utilizarán los niveles siguientes. La evidencia descrita en cada fila de las rúbricas define qué significa cumplir completamente.')
table(['Nivel','Regla de evaluación','Porcentaje'],[
('Logrado','Presenta toda la evidencia requerida, correctamente construida y suficientemente explicada.','100%'),
('Mayormente logrado','Cumple lo esencial; las omisiones o errores menores no modifican la conclusión principal.','75%'),
('Parcialmente logrado','Presenta evidencia relevante, pero errores u omisiones afectan una parte sustantiva del resultado.','50%'),
('Insuficiente','Presenta elementos aislados; los errores u omisiones impiden sostener el análisis solicitado.','25%'),
('No presentado','No existe evidencia evaluable del criterio.','0%')],[3.4,11.2,2.4])
h('Ejemplo de un análisis bivariado sobre 5 puntos',2)
p('5 puntos: tabla o resumen, gráfico y prueba adecuados, con hipótesis y supuestos fundamentados. 3,75 puntos: análisis correcto con una omisión menor de documentación. 2,5 puntos: análisis parcialmente correcto con un error importante en denominadores, prueba o supuestos. 1,25 puntos: presenta un cruce que no permite sostener una comparación estadística válida. 0 puntos: no presenta el análisis.')
h('Reglas específicas de duración y participación',2)
p('Duración: 2 puntos entre 8 y 10 minutos; 1 punto si se desvía hasta un minuto del intervalo; 0 puntos si la desviación es mayor.')
p('Participación: 3 puntos si todos presentan sustantivamente y de manera integrada; 1,5 puntos si todos presentan, pero alguna participación es meramente nominal o el trabajo aparece fragmentado; 0 puntos si falta la presentación de algún integrante, salvo una situación excepcional acordada con el equipo docente.')
p('No se redondearán los puntajes parciales antes de sumarlos. Se suman los componentes sobre 60 y 40 puntos; no corresponde volver a ponderarlos.')
h('Registro de calificación',2)
p('Grupo e integrantes: __________________________________________________')
table(['Componente','Puntaje obtenido','Máximo'],[['Colab','________','60'],['Video','________','40'],['Total','________','100']],[8.5,5,3.5])
p('Nota del trabajo final: __________    Exigencia: pendiente de confirmación.')
p('Observaciones: ______________________________________________________')
d.save(out)
print(out.resolve())
