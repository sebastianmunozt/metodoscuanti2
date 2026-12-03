from pathlib import Path
from docx import Document
from docx.shared import Pt, Cm, RGBColor
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.enum.table import WD_CELL_VERTICAL_ALIGNMENT
from docx.oxml import OxmlElement
from docx.oxml.ns import qn

src=Path('evaluaciones/trabajos/trabajo_final/rubrica_trabajo_final_2026.docx')
out=src.with_name('rubrica_trabajo_final_2026_completada.docx')
d=Document(src)
replacements={
'Selección de variables todas las variables sociodemográficas, junto con las variables específicas de su grupo':'Selección de todas las variables sociodemográficas obligatorias, junto con las variables específicas de su grupo.',
'Si amerita, recodificar variables y explicar en cuáles las realizó y por qué.':'Si corresponde, recodifiquen variables e indiquen cuáles transformaron, cómo lo hicieron y por qué.',
'Tres análisis bivariados distintos vinculados con el objetivo. Incluya pruebas de hipótesis correspondientes,':'Tres análisis bivariados distintos vinculados con el objetivo, con sus correspondientes pruebas de hipótesis.',
'Dar ejemplo de cómo se haría.':'La sección 6 presenta un ejemplo de organización del Colab: descriptivo, código, resultado e interpretación.',
}
for p in list(d.paragraphs):
    tx=p.text.strip()
    if tx in replacements:p.text=replacements[tx]
    elif tx in ['Descriptivo de X','Código','Explicación']:
        p._element.getparent().remove(p._element)
    elif 'Existe un Google colab (mostrar link)' in tx:
        p.text='Los intereses profesionales se procesarán como respuesta múltiple. Las otras preguntas múltiples corresponden a los grupos cuyos módulos las incluyen. El Colab de apoyo muestra su procesamiento:'
        link=OxmlElement('w:hyperlink')
        rid=p.part.relate_to('https://colab.research.google.com/drive/1y2DJPh5d5B51g_zqbwQA0oD-pszC7-Or?usp=sharing','http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink',is_external=True)
        link.set(qn('r:id'),rid)
        r=OxmlElement('w:r');pr=OxmlElement('w:rPr');color=OxmlElement('w:color');color.set(qn('w:val'),'0563C1');pr.append(color);r.append(pr)
        t=OxmlElement('w:t');t.text=' Abrir cuaderno de procesamientos iniciales';r.append(t);link.append(r);p._p.append(link)

# Alinear el criterio con la selección completa solicitada por el docente.
for table in d.tables:
    for row in table.rows:
        if row.cells[0].text=='Selección y tratamiento de variables':
            row.cells[1].text='Incluye todas las sociodemográficas obligatorias y las variables del módulo; justifica su uso, comprueba las recodificaciones y trata correctamente originales, filtros, faltantes y múltiples cuando corresponde.'

def p(text,bold=False):
    pa=d.add_paragraph();pa.add_run(text).bold=bold;return pa
def h(text,level=1):d.add_heading(text,level)
def code(text):
    pa=d.add_paragraph();pa.paragraph_format.space_before=Pt(5);pa.paragraph_format.space_after=Pt(7)
    pa.paragraph_format.line_spacing=1.0;pa.paragraph_format.keep_together=True
    run=pa.add_run(text);run.font.name='Consolas';run.font.size=Pt(9)
def simple_table(headers,rows,widths):
    table=d.add_table(rows=1,cols=len(headers));table.autofit=False
    for c,w in zip(table.columns,widths):c.width=Cm(w)
    for c,t,w in zip(table.rows[0].cells,headers,widths):c.text=t;c.width=Cm(w)
    for row in rows:
        for c,t,w in zip(table.add_row().cells,row,widths):c.text=str(t);c.width=Cm(w)
    for i,row in enumerate(table.rows):
        pr=row._tr.get_or_add_trPr();pr.append(OxmlElement('w:cantSplit'))
        if i==0:pr.append(OxmlElement('w:tblHeader'))
        for j,c in enumerate(row.cells):
            c.vertical_alignment=WD_CELL_VERTICAL_ALIGNMENT.CENTER
            tc=c._tc.get_or_add_tcPr();b=OxmlElement('w:tcBorders')
            for edge in ['top','left','bottom','right']:
                e=OxmlElement('w:'+edge)
                for k,v in [('val','single'),('sz','4'),('color','D9D9D9')]:e.set(qn('w:'+k),v)
                b.append(e)
            tc.append(b)
            if i==0:
                sh=OxmlElement('w:shd');sh.set(qn('w:fill'),'DEE8F2');tc.append(sh)
            for pa in c.paragraphs:
                pa.paragraph_format.space_before=Pt(4);pa.paragraph_format.space_after=Pt(4)
                if j>0:pa.alignment=WD_ALIGN_PARAGRAPH.CENTER
                for r in pa.runs:r.font.size=Pt(10);r.bold=i==0
    return table

d.add_page_break()
h('6 Ejemplo de un descriptivo en el Colab')
p('Este ejemplo utiliza la base depurada entregada. Su propósito es mostrar el formato esperado: una celda de texto que anuncia el análisis, una celda de código, el resultado y una interpretación propia. No reemplaza los tres gráficos exigidos del módulo del grupo.')
h('Celda de texto que presenta el análisis',2)
p('Distribución del estudiantado según clase social declarada. Se utiliza clase_social_r, que agrupa clase baja con media baja, mantiene clase media y agrupa media alta con alta. El objetivo es describir la composición social declarada de quienes respondieron la encuesta.')
h('Celda de código para construir la tabla',2)
code('''f_clase_social <- base_antropologia %>%
  filter(!is.na(clase_social_r), clase_social_r != "") %>%
  count(clase_social_r) %>%
  mutate(Porcentaje = round(n / sum(n) * 100, 1)) %>%
  arrange(desc(Porcentaje)) %>%
  rename(Frecuencia = n)

f_clase_social''')
p('Este bloque supone que previamente se cargaron tidyverse y la base como base_antropologia. No es necesario volver a crear clase_social_r, porque está incluida en la base entregada.')
h('Resultado con la base entregada',2)
simple_table(['Clase social declarada','Frecuencia','Porcentaje'],[
['Clase media',59,'48,0%'],['Clase baja y media baja',53,'43,1%'],['Clase media alta y alta',11,'8,9%'],['Total',123,'100,0%']],[10.5,3,3.5])
h('Celda de texto con la interpretación',2)
p('De las 123 personas con respuesta válida, 59 se identifican con la clase media (48,0%), 53 con la clase baja o media baja (43,1%) y 11 con la clase media alta o alta (8,9%). La categoría más frecuente es clase media y supera en 4,9 puntos porcentuales a clase baja y media baja. No hay respuestas faltantes en esta variable en la base entregada.')
p('Estos resultados describen la pertenencia de clase declarada por las personas encuestadas; no constituyen una medición objetiva de su posición socioeconómica ni permiten generalizar por sí solos a todo el estudiantado.')

d.add_page_break()
h('Gráfico que acompaña el descriptivo',1)
p('En una celda de código posterior, elaboren el gráfico y mantengan la interpretación junto a la tabla y la figura. reorder() fija el orden descendente en el eje; arrange() por sí solo no lo garantiza.')
code('''ggplot(f_clase_social,
       aes(x = reorder(clase_social_r, -Porcentaje),
           y = Porcentaje, fill = clase_social_r)) +
  geom_col() +
  geom_text(aes(label = paste0(Porcentaje, "%")), vjust = -0.4) +
  scale_fill_viridis_d(guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 20, hjust = 1)) +
  labs(
    x = NULL, y = "Porcentaje de respuestas válidas",
    title = "Clase social declarada por el estudiantado",
    subtitle = paste("Respuestas válidas: n =",
                     sum(f_clase_social$Frecuencia)),
    caption = paste("Fuente: Encuesta de estudiantes de Antropología,",
                    "Universidad Alberto Hurtado, 2026.")
  )''')
h('7 Forma de envío del trabajo')
p('Un integrante realizará un único envío por grupo, el 17 de diciembre de 2026, dirigido simultáneamente a ambos correos:',True)
bullet=d.add_paragraph('Profesor: semunoz@uahurtado.cl','List Bullet')
d.add_paragraph('Ayudante: franroco21@gmail.com','List Bullet')
p('Asunto del correo: Métodos Cuantitativos II 2026 - Trabajo final - Grupo [nombre o número].')
p('El correo debe contener:')
for text in [
'Nombre o número del grupo y nombre completo de todos sus integrantes.',
'Archivo adjunto .ipynb, guardado después de ejecutar las celdas, con tablas, gráficos e interpretaciones visibles. Nombre sugerido: trabajo_final_grupo_XX.ipynb.',
'Enlace al mismo cuaderno de Colab, compartido con el profesor y la ayudante con permisos de edición.',
'Enlace al video de 8 a 10 minutos, alojado en Google Drive y compartido con ambos con permisos de lectura y reproducción. No es necesario adjuntar el video al correo.',
'Si utilizaron archivos adicionales indispensables para ejecutar el cuaderno, adjúntenlos o incluyan un enlace de descarga accesible. No envíen la base original con datos identificatorios.']:
    d.add_paragraph(text,'List Bullet')
p('Antes de enviar, comprueben que los enlaces abran y que ambos destinatarios tengan acceso. El Colab y el video deben corresponder a la misma versión del trabajo. No se solicita un informe escrito ni un envío separado por estudiante.')

# Evitar la línea de título heredada de Word.
for root in [d._element,d.styles.element]:
    for e in list(root.iter(qn('w:pBdr'))):e.getparent().remove(e)
d.save(out)
print(out.resolve())
