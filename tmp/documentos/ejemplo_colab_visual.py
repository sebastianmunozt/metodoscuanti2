from pathlib import Path
from reportlab.pdfgen import canvas
from reportlab.pdfbase import pdfmetrics
from reportlab.pdfbase.ttfonts import TTFont
from reportlab.lib.colors import HexColor
from reportlab.lib.utils import simpleSplit
import pypdfium2 as pdfium
from docx import Document
from docx.shared import Cm, Pt
from docx.oxml import OxmlElement
from docx.oxml.ns import qn

folder=Path('tmp/documentos/ejemplo_colab');folder.mkdir(parents=True,exist_ok=True)
pdfmetrics.registerFont(TTFont('UI','C:/Windows/Fonts/segoeui.ttf'))
pdfmetrics.registerFont(TTFont('UIBold','C:/Windows/Fonts/segoeuib.ttf'))
pdfmetrics.registerFont(TTFont('Code','C:/Windows/Fonts/consola.ttf'))
pdfpath=folder/'ejemplo_colab.pdf'
c=canvas.Canvas(str(pdfpath),pagesize=(760,1040))
def text(x,y,s,font='UI',size=13,color='#202124'):
 c.setFillColor(HexColor(color));c.setFont(font,size);c.drawString(x,y,s)
def lines(x,y,s,width=650,font='UI',size=13,leading=19):
 for line in simpleSplit(s,font,size,width):text(x,y,line,font,size);y-=leading
 return y
def label(y,s):text(58,y,s,'UIBold',15,'#174EA6')
c.setFillColor(HexColor('#FFFFFF'));c.rect(0,0,760,1040,fill=1,stroke=0)
c.setFillColor(HexColor('#F8F9FA'));c.rect(0,950,760,90,fill=1,stroke=0)
text(22,1006,'co','UIBold',25,'#E8710A')
text(76,1008,'trabajo_final_grupo_XX.ipynb','UI',18)
text(76,980,'Archivo    Editar    Ver    Insertar    Entorno de ejecución    Ayuda','UI',11,'#5F6368')
text(34,930,'+ Código       + Texto','UI',13,'#5F6368')
text(672,930,'R','UIBold',14,'#174EA6')

label(893,'a) Descripción de lo que se hace')
text(58,861,'Distribución según clase social declarada','UIBold',18)
lines(58,833,'Se describe la clase social declarada por las personas encuestadas. Se utiliza clase_social_r, que agrupa baja con media baja, mantiene media y agrupa media alta con alta.',size=13)

label(751,'b) Código de lo que se hace')
c.setFillColor(HexColor('#F8F9FA'));c.setStrokeColor(HexColor('#DADCE0'));c.roundRect(45,499,685,228,5,fill=1,stroke=1)
text(14,699,'[1]','Code',11,'#5F6368')
c.setFillColor(HexColor('#5F6368'));c.circle(29,711,10,fill=1,stroke=0)
c.setFillColor(HexColor('#FFFFFF'));p=c.beginPath();p.moveTo(26,716);p.lineTo(26,706);p.lineTo(34,711);p.close();c.drawPath(p,fill=1,stroke=0)
code_lines=[
'f_clase_social <- base_antropologia %>%',
'  filter(!is.na(clase_social_r), clase_social_r != "") %>%',
'  count(clase_social_r) %>%',
'  mutate(Porcentaje = round(n / sum(n) * 100, 1)) %>%',
'  arrange(desc(Porcentaje)) %>%',
'  rename(Frecuencia = n)',
'',
'f_clase_social']
for i,line in enumerate(code_lines):text(62,699-i*23,line,'Code',12.2,'#174EA6' if '%>%' in line else '#202124')
text(62,516,'Supone paquetes y base cargados en las celdas anteriores.','UI',10.5,'#5F6368')

label(466,'c) Salida del código')
text(58,442,'Una tabla con 3 filas y 3 columnas','UI',11,'#5F6368')
ys=[411,377,343,309]
c.setFillColor(HexColor('#F1F3F4'));c.rect(58,395,652,29,fill=1,stroke=0)
text(69,405,'clase_social_r','UIBold',12)
text(453,405,'Frecuencia','UIBold',12)
text(579,405,'Porcentaje','UIBold',12)
rows=[('Clase media','59','48.0'),('Clase baja y media baja','53','43.1'),('Clase media alta y alta','11','8.9')]
for y,row in zip([371,337,303],rows):
 for x,t in zip([69,476,603],row):text(x,y,t,'UI',13)
 c.setStrokeColor(HexColor('#E8EAED'));c.line(58,y-10,710,y-10)

label(260,'d) Interpretación en una celda de texto')
y=lines(58,230,'De 123 respuestas válidas, 59 personas se identifican con la clase media (48,0%), 53 con la clase baja o media baja (43,1%) y 11 con la clase media alta o alta (8,9%). La categoría más frecuente es clase media y supera en 4,9 puntos porcentuales a clase baja y media baja. No hay respuestas faltantes.',size=13,leading=19)
lines(58,y-10,'Los resultados describen la pertenencia de clase declarada, no una medición objetiva de posición socioeconómica. No permiten generalizar por sí solos a todo el estudiantado.',size=13,leading=19)
text(58,33,'Recreación didáctica de celdas de Colab con resultados de la base entregada.','UI',10,'#5F6368')
c.save()
pdf=pdfium.PdfDocument(str(pdfpath));png=folder/'ejemplo_colab.png';pdf[0].render(scale=2).to_pil().save(png)

src=Path('evaluaciones/trabajos/trabajo_final/rubrica_trabajo_final_2026_completada.docx')
d=Document(src)
for pa in d.paragraphs:
 if pa.text.startswith('Interpretaciones en celdas de texto, junto a sus tablas, gráficos y pruebas.'):
  pa.text='Interpretaciones en celdas de texto, junto a sus tablas, gráficos y pruebas.'
 if pa.text.startswith('Al menos tres gráficos univariados de variables relevantes del módulo.'):
  pa.text='Al menos tres gráficos univariados de variables relevantes del módulo. Se valorará la variedad de tipos de gráficos cuando sea pertinente para las variables y el objetivo.'
 if pa.text.strip()=='En un bloque de texto:':pa.text='Las interpretaciones deben redactarse en bloques de texto junto a sus resultados:'
for table in d.tables:
 for row in table.rows:
  if row.cells[0].text=='Gráficos univariados':
   row.cells[1].text='Presenta al menos tres gráficos relevantes del módulo, correctos y legibles, con títulos, fuente y theme_minimal(). Ordena las barras de mayor a menor y utiliza distintos tipos de gráficos cuando son pertinentes. La variedad se valora dentro de estos 10 puntos.'
# Sustituir el ejemplo anterior por la imagen, conservando el envío y todo lo demás.
body=d.element.body
children=list(body)
start=next(i for i,e in enumerate(children) if ''.join(e.itertext()).startswith('6 Ejemplo de un descriptivo en el Colab'))
end=next(i for i,e in enumerate(children) if ''.join(e.itertext()).startswith('7 Forma de envío del trabajo'))
anchor=children[end]
for e in children[start:end]:body.remove(e)
# Construir párrafos al final y trasladarlos antes de la sección 7.
new=[]
pa=d.add_heading('6 Ejemplo de organización del Colab',1);pa.paragraph_format.page_break_before=True;new.append(pa._p)
pa=d.add_paragraph('La imagen muestra las cuatro partes esperadas en el cuaderno. El ejemplo utiliza resultados reales de la base depurada; cada grupo debe desarrollar sus propias interpretaciones.');new.append(pa._p)
pa=d.add_paragraph();pa.paragraph_format.space_after=Pt(0);pa.add_run().add_picture(str(png.resolve()),width=Cm(16.3));new.append(pa._p)
for e in new:anchor.addprevious(e)
from docx.text.paragraph import Paragraph
Paragraph(anchor,d).paragraph_format.page_break_before=True
# Eliminar posibles líneas decorativas heredadas y conservar enlaces reales.
for root in [d._element,d.styles.element]:
 for e in list(root.iter(qn('w:pBdr'))):e.getparent().remove(e)
out=src.with_name('rubrica_trabajo_final_2026_ejemplo_colab.docx');d.save(out)
print(out.resolve())
