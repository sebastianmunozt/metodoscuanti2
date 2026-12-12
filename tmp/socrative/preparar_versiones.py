from pathlib import Path
from PIL import Image, ImageDraw, ImageFont
import zipfile, json

OUT=Path('evaluaciones/cuestionarios_socrative')
OUT.mkdir(parents=True,exist_ok=True)
FONT='C:/Windows/Fonts/segoeui.ttf'
BOLD='C:/Windows/Fonts/segoeuib.ttf'
MONO='C:/Windows/Fonts/consola.ttf'
BG='#FFFFFF';INK='#172B3A';BLUE='#174E76';MUTED='#506472';LINE='#CAD5DD';PALE='#EAF1F6'
def font(size,bold=False,mono=False):return ImageFont.truetype(MONO if mono else BOLD if bold else FONT,size)
def wrap(text,f,width):
    canvas=ImageDraw.Draw(Image.new('RGB',(1,1)))
    lines=[]
    for para in text.split('\n'):
        if not para:lines.append('');continue
        line=''
        for word in para.split():
            nxt=(line+' '+word).strip()
            if line and canvas.textlength(nxt,font=f)>width:lines.append(line);line=word
            else:line=nxt
        lines.append(line)
    return lines
def header(title):
    return [('title',title),('space',18)]
def save_image(path,blocks,width=1500):
    margin=55;available=width-2*margin
    layout=[];height=margin
    for kind,value in blocks:
        if kind=='space':height+=value;layout.append((kind,value));continue
        if kind in ['title','text','note']:
            size={'title':42,'text':34,'note':26}[kind]
            f=font(size,kind=='title');lines=wrap(value,f,available)
            h=len(lines)*(size+13)+16
            layout.append((kind,(lines,f,size,h)));height+=h
        elif kind=='code':
            lines=value.splitlines();f=font(31,mono=True)
            assert max(ImageDraw.Draw(Image.new('RGB',(1,1))).textlength(x,font=f) for x in lines)<available-46
            h=len(lines)*43+46;layout.append((kind,(lines,f,h)));height+=h+18
        elif kind=='table':
            headers,rows,colwidths=value;fr=font(32);fh=font(32,True)
            processed=[]
            for i,row in enumerate([headers]+rows):
                chunks=[wrap(str(t),fh if i==0 else fr,w-36) for t,w in zip(row,colwidths)]
                rh=max(len(x) for x in chunks)*43+30
                processed.append((chunks,rh))
            h=sum(x[1] for x in processed)
            layout.append((kind,(processed,colwidths,fr,fh,h)));height+=h+20
    height+=margin
    im=Image.new('RGB',(width,height),BG);d=ImageDraw.Draw(im);y=margin
    for kind,val in layout:
        if kind=='space':y+=val
        elif kind in ['title','text','note']:
            lines,f,size,h=val
            for j,line in enumerate(lines):d.text((margin,y+j*(size+13)),line,font=f,fill=BLUE if kind=='title' else MUTED if kind=='note' else INK)
            y+=h
        elif kind=='code':
            lines,f,h=val;d.rounded_rectangle((margin,y,width-margin,y+h),radius=8,fill='#F4F6F8',outline=LINE,width=2)
            for j,line in enumerate(lines):d.text((margin+23,y+20+j*43),line,font=f,fill=INK)
            y+=h+18
        elif kind=='table':
            rows,widths,fr,fh,h=val
            for i,(chunks,rh) in enumerate(rows):
                x=margin
                for j,(ls,cw) in enumerate(zip(chunks,widths)):
                    d.rectangle((x,y,x+cw,y+rh),fill=BLUE if i==0 else PALE if i==len(rows)-1 else BG,outline=LINE,width=2)
                    ff=fh if i in [0,len(rows)-1] else fr
                    for k,t in enumerate(ls):
                        tx=x+18 if j==0 else x+(cw-d.textlength(t,font=ff))/2
                        d.text((tx,y+12+k*43),t,font=ff,fill=BG if i==0 else INK)
                    x+=cw
                y+=rh
            y+=20
    path.parent.mkdir(exist_ok=True,parents=True);im.save(path)

versions={
'A':{
 'freq':(['Participación en organizaciones','Frecuencia','Porcentaje'],[['Participa','42','35%'],['No participa','78','65%'],['Total','120','100%']]),
 'freqopts':['Participan 35 estudiantes en organizaciones.','El 65% de las personas encuestadas no participa en organizaciones.','El 42% de las personas encuestadas participa en organizaciones.','La mayoría de las personas encuestadas participa en organizaciones.'],
 'recdesc':'Se quiere agrupar “Clase baja” y “Clase media baja”, conservando las demás respuestas.',
 'code':'base_antropologia <- base_antropologia %>%\n  mutate(clase_social_r = case_when(\n    _____ ~ "Clase baja y media baja",\n    TRUE ~ clase_social\n  ))',
 'codeopts':['clase_social == "Clase baja"','clase_social != "Clase media"','clase_social %in% c("Clase baja", "Clase media baja")','clase_social %in% c("Clase media", "Clase media alta")'],
 'cross':(['Participación en organizaciones','Ingreso hasta 2021','Ingreso desde 2022'],[['Participa','60%','35%'],['No participa','40%','65%'],['Total por columna','100%','100%']]),
 'crossopts':['Entre quienes ingresaron hasta 2021, el 60% participa en organizaciones.','Entre quienes participan, el 60% ingresó hasta 2021.','El 35% del total de personas encuestadas participa en organizaciones.','Entre quienes no participan, el 65% ingresó desde 2022.'],
 'testdesc':'Se desea estudiar la asociación entre participación en apuestas online (sí/no) y dificultades económicas (sí/no). La tabla es de 2 × 2, las observaciones son independientes y hay frecuencias esperadas menores que 5.',
 'testq':'¿Cuál de las siguientes es una prueba exacta apropiada?',
 'testopts':['Prueba t de Student.','Correlación de Pearson.','ANOVA.','Test exacto de Fisher.'],
 'pdesc':'Una prueba de asociación obtiene p = 0,032, con un nivel de significación de 0,05. H0 establece que las variables son independientes.',
 'popts':['No se rechaza H0 porque el valor p es menor que 0,05.','Se rechaza H0: existe evidencia de asociación, sin que esto demuestre causalidad.','Se demuestra que una variable causa cambios en la otra.','La probabilidad de que H0 sea verdadera es exactamente 3,2%.'],
 'keys':['B','C','A','D','B']},
'B':{
 'freq':(['Participación extracurricular','Frecuencia','Porcentaje'],[['Participa','45','30%'],['No participa','105','70%'],['Total','150','100%']]),
 'freqopts':['El 70% de las personas encuestadas no participa en actividades extracurriculares.','Participan 30 personas en actividades extracurriculares.','El 45% de las personas encuestadas participa en actividades extracurriculares.','La mayoría de las personas encuestadas participa en actividades extracurriculares.'],
 'recdesc':'Se quiere clasificar como “Pre-pandemia” a quienes ingresaron hasta 2019.',
 'code':'base_antropologia <- base_antropologia %>%\n  mutate(anio_ingreso_r = case_when(\n    _____ ~ "Pre-pandemia",\n    anio_ingreso %in% c(2020, 2021) ~ "Pandemia",\n    anio_ingreso >= 2022 ~ "Post-pandemia",\n    TRUE ~ NA_character_\n  ))',
 'codeopts':['anio_ingreso == 2019','anio_ingreso >= 2019','anio_ingreso %in% c(2019, 2020, 2021)','anio_ingreso <= 2019'],
 'cross':(['Participación extracurricular','Traslado de hasta 60 minutos','Traslado de más de 60 minutos'],[['Participa','55%','30%'],['No participa','45%','70%'],['Total por columna','100%','100%']]),
 'crossopts':['Entre quienes no participan, el 70% tiene un traslado de más de 60 minutos.','Entre quienes participan, el 55% tiene un traslado de hasta 60 minutos.','Entre quienes tienen un traslado de más de 60 minutos, el 30% participa.','El 45% del total de personas encuestadas no participa.'],
 'testdesc':'Se quiere comparar el promedio de horas de sueño entre dos grupos independientes: estudiantes que trabajan y estudiantes que no trabajan. Se cumplen los supuestos de normalidad y homogeneidad de varianzas.',
 'testq':'¿Cuál es la prueba pertinente?',
 'testopts':['Chi-cuadrado de independencia.','Prueba t de Student para muestras independientes.','Test exacto de Fisher.','Correlación de Pearson.'],
 'pdesc':'Una prueba de comparación de medias obtiene p = 0,180, con un nivel de significación de 0,05. H0 establece que las medias de los dos grupos son iguales.',
 'popts':['Se rechaza H0 porque el valor p es mayor que cero.','Se demuestra que las medias poblacionales son exactamente iguales.','La probabilidad de que H0 sea verdadera es exactamente 18%.','No se rechaza H0: no hay evidencia suficiente de una diferencia entre las medias al nivel de significación utilizado.'],
 'keys':['A','D','C','B','D']},
'C':{
 'freq':(['Trabajo remunerado','Frecuencia','Porcentaje'],[['Trabaja','56','40%'],['No trabaja','84','60%'],['Total','140','100%']]),
 'freqopts':['Trabajan 40 personas.','El 56% de las personas encuestadas trabaja.','El 60% de las personas encuestadas no realiza trabajo remunerado.','La mayoría de las personas encuestadas realiza trabajo remunerado.'],
 'recdesc':'Se quiere agrupar exactamente las edades entre 18 y 23 años, dejando las demás como datos faltantes.',
 'code':'base_antropologia <- base_antropologia %>%\n  mutate(edad_r = case_when(\n    _____ ~ "18 a 23 años",\n    TRUE ~ NA_character_\n  ))',
 'codeopts':['edad %in% c(18, 19, 20, 21, 22, 23)','edad %in% c(18, 23)','edad >= 18','edad <= 23'],
 'cross':(['Uso de pantallas antes de dormir','Trabaja','No trabaja'],[['Todos los días','65%','45%'],['Algunos días o nunca','35%','55%'],['Total por columna','100%','100%']]),
 'crossopts':['Entre quienes usan pantallas todos los días, el 65% trabaja.','Entre quienes trabajan, el 65% usa pantallas todos los días antes de dormir.','El 45% del total de personas encuestadas usa pantallas todos los días.','Entre quienes usan pantallas algunos días o nunca, el 55% no trabaja.'],
 'testdesc':'Se quiere comparar el promedio de horas de sueño entre tres grupos independientes, definidos por su período de ingreso a la carrera. Se cumplen los supuestos de normalidad y homogeneidad de varianzas.',
 'testq':'¿Cuál es la prueba pertinente para comparar conjuntamente las tres medias?',
 'testopts':['Test exacto de Fisher.','Chi-cuadrado de independencia.','Correlación de Pearson.','ANOVA de un factor.'],
 'pdesc':'Un ANOVA obtiene p = 0,014, con un nivel de significación de 0,05. H0 establece que las medias de los tres grupos son iguales.',
 'popts':['Se rechaza H0: existe evidencia de que al menos una media difiere, pero el resultado no identifica por sí solo entre qué grupos está la diferencia.','No se rechaza H0 porque el valor p es menor que 0,05.','Se demuestra que todos los grupos tienen medias diferentes entre sí.','Se demuestra que el período de ingreso causa diferencias en las horas de sueño.'],
 'keys':['C','A','B','D','A']}}

keylines=['PAUTA DOCENTE - NO COMPARTIR CON ESTUDIANTES','Cada pregunta vale 1 punto. Total por versión: 5 puntos.','']
manifest=[]
for version,v in versions.items():
    folder=OUT/f'version_{version}';folder.mkdir(exist_ok=True)
    images=[f'{version}_{i:02}.png' for i in range(1,6)]
    save_image(folder/images[0],header('Frecuencias y porcentajes')+[
        ('table',(*v['freq'],[750,320,320])),('note','Datos ficticios. Frecuencias y porcentajes ya calculados.')])
    save_image(folder/images[1],header('Recodificación de variables en R')+[
        ('text',v['recdesc']),('code',v['code']),('note','Seleccione la condición que reemplaza _____. Las alternativas se muestran por separado.')])
    for letter,condition in zip('ABCD',v['codeopts']):
        name=f'{version}_02_alternativa_{letter}.png'
        save_image(folder/name,[('code',condition)],width=1400)
    # Comprobar sumas por columna antes de dibujar la tabla.
    assert all(sum(int(row[j].replace('%','')) for row in v['cross'][1][:-1])==100 for j in [1,2])
    save_image(folder/images[2],header('Tabla de contingencia')+[
        ('text','Porcentajes por columna: cada columna suma 100%.'),
        ('table',(*v['cross'],[650,370,370])),('note','Datos ficticios. Interprete el porcentaje dentro del grupo que encabeza cada columna.')])
    save_image(folder/images[3],header('Elección de una prueba de hipótesis')+[
        ('text',v['testdesc']),('space',10),('text',v['testq']),('note','No es necesario realizar cálculos.')])
    save_image(folder/images[4],header('Interpretación del valor p')+[
        ('text',v['pdesc']),('space',10),('text','¿Cuál es la conclusión correcta?'),('note','El valor p y el nivel de significación están proporcionados.')])
    prompts=[
        'Observe la tabla de la imagen. ¿Cuál es la interpretación correcta?',
        'Observe el código de la imagen. ¿Qué condición debe reemplazar el espacio _____?',
        'La tabla presenta porcentajes por columna. ¿Cuál es la interpretación correcta?',
        v['testdesc']+'\n\n'+v['testq'],
        v['pdesc']+'\n\n¿Cuál es la conclusión correcta?']
    opts=[v['freqopts'],v['codeopts'],v['crossopts'],v['testopts'],v['popts']]
    guide=[f'VERSIÓN {version} - GUÍA DOCENTE PARA CARGAR EN SOCRATIVE',
       'Cinco preguntas de opción múltiple. Una respuesta correcta por pregunta.',
       '1 punto por pregunta. No se requieren cálculos ni ejecución de R.',
       'Todos los datos son ficticios. Esta guía incluye las respuestas: no distribuir.',
       'Cargue una imagen principal por pregunta. En pregunta 2, cargue además la imagen de código en cada alternativa.',
       'Si Socrative requiere texto para esas alternativas, escriba «Opción A», «Opción B», etc., y adjunte la imagen correspondiente.','']
    for i,(prompt,options,key,img) in enumerate(zip(prompts,opts,v['keys'],images),1):
        guide += [f'PREGUNTA {i}',prompt,f'IMAGEN PRINCIPAL: {img}','ALTERNATIVAS']
        for letter,option in zip('ABCD',options):
            guide.append(f'{letter}. {option}')
            if i==2:guide.append(f'   Imagen para esta alternativa: {version}_02_alternativa_{letter}.png')
        guide += [f'RESPUESTA CORRECTA: {key}', '']
        manifest.append({'version':version,'pregunta':i,'imagen':str(folder/img),'respuesta':key})
    (folder/f'version_{version}_preguntas_alternativas_respuestas.txt').write_text('\n'.join(guide),encoding='utf-8-sig')
    keylines.append(f'Versión {version}: '+ ' | '.join(f'{i}: {k}' for i,k in enumerate(v['keys'],1)))
(OUT/'pauta_respuestas.txt').write_text('\n'.join(keylines),encoding='utf-8-sig')
(OUT/'LEEME.txt').write_text('''MATERIALES PARA SOCRATIVE

Cada carpeta contiene una versión de cinco preguntas:
- Cinco imágenes principales, numeradas 01 a 05.
- Cuatro imágenes adicionales para las alternativas de código de la pregunta 2.
- Una guía con pregunta, alternativas y respuesta correcta, lista para copiar.

En Socrative cree preguntas de opción múltiple con cuatro alternativas y 1 punto.
Adjunte la imagen principal en el panel de imagen de la pregunta.
En la pregunta 2, adjunte también la imagen correspondiente a cada alternativa.
Las preguntas 4 y 5 pueden cargarse solo como texto si lo prefiere; se incluyen
imágenes con sus enunciados para mantener una presentación uniforme.

Las imágenes NO contienen las respuestas correctas. Las guías y la pauta SÍ:
son documentos de uso docente, no material para entregar a estudiantes.

No se requieren cálculos. Las tablas de contingencia presentan porcentajes por
columna y cada columna suma 100%. Los datos son ficticios.

Descomprima el ZIP antes de subir las imágenes. No es un archivo de importación
automática de Socrative: las preguntas y sus imágenes se cargan en el editor.
''',encoding='utf-8-sig')
zip_path=OUT/'tres_versiones_socrative_con_imagenes.zip'
with zipfile.ZipFile(zip_path,'w',zipfile.ZIP_DEFLATED) as z:
    for path in sorted(OUT.rglob('*')):
        if path.is_file() and path!=zip_path:z.write(path,path.relative_to(OUT))
assert len(list(OUT.rglob('*.png')))==27
for path in OUT.rglob('*.png'):
    im=Image.open(path);assert im.width>=1400;im.verify()
print('27 imágenes verificadas, 3 guías y pauta docente.')
print(zip_path.resolve())
