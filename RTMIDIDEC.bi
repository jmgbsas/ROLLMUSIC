
#include once  "file.bi"
'#include "mod_rtmidi_c.bi"
''#Inclib  "rtmidi.dll" 'usa librerias estaticas
'#Inclib  "rtmidi"  '''uso al dedeisco rtmidi.dll
'#include "fbthread.bi"
'#Include "crt.bi" ' QSORT


Declare Function restar (notaRoll As Integer) As Integer

Declare Sub playAll(Roll As inst)
Declare Sub duracion (old_time As Double,tiempoFigura As Double)
Declare Sub pedaloff(portsal As UByte)
Declare Sub allSoundoff(canal As UByte,portsal As UByte)
Declare Sub alloff(canal As UByte,portsal As UByte)
Declare Sub listports()
Declare Sub sleep5dm()
Declare Function sumar( ByVal ind As Integer) As Integer
'Declare Sub trasponerRoll(cant As integer)
'Declare Sub trasponerGrupo(cant As integer)
'Declare Sub moverZonaRoll(cant As Integer)
'Declare Sub correcciondeNotas()

Declare Sub abrirPortoutEjec(j As Integer)


Dim Shared messageCallback(1 To 21) As UByte
Dim Shared message(1 To 21) As UByte 'agregado
Dim Shared msgin  (1 To 8192) As UByte ' message in futuro secuencia veremos si ahce falta
' maximo seria para un acorde de 5 por ejemplo
' 5 notas + velocidad y canal = 7 bytes...para note on
' si tomamos 10 dedos de las 2 manos serian 10 notas+ vel + canal = 12
' podriamos agregar Pb pitch bend pan y otros? (ver en el manual que parametros podemos poner)
' si agregamos velocidad distinta para cada nota serian mal la distinta velocidad siempre ocupa un lugar
' 10 mas canal = 12 bytes...maximo
' podriamos agregar presion  aftertouch pitch bend pan etc pero serin mensajes independientes
'16 bytes maximo,,,y ta esta defiido de 21 sobra.
'Dim errorString As ZString Ptr
Common Shared pmsg As Integer Ptr 'cambiado a shared
Common Shared pmsgCallBack As Integer Ptr 'cambiado a shared
pmsg = @message(1)
pmsgCallBack = @messageCallback(1)
Common Shared ptoca As UByte Ptr
''p= @message(1)
Common Shared pp As Integer Ptr 'para callback futuros datos usuario
Dim size As UInteger<64>
'Dim sizeptr As UInteger<64> Ptr = @size
Dim Shared As UInteger portsin=0, portsout =0 'constantes,
'no confundir con portin y portout que son variables

''Dim Shared As integer tiempoPatron=240 ' cuantas negras en un minuto default

Dim Shared As Double old_time_on=0,old_time_off=0,old_time_on_int=0,old_time_off_int=0
Static Shared As Integer jply=0, indEscala=1
'e lpatron es la negra ej I=60 ergo todo sera relativo A la negra q dura 1 seg
' 09-06-2021 agregue 0 en relDur para evitar cancelaciones pero ojo puede
' tapar otros errores quE el tiempo se calcule como cero y siga y
'se pierda el tiemp anterior supongamos en un espacio en blanco agregado
' en una ligadura pero eso lo prohibimos por ahora como uso y listo
' si I=120 -> I=60 *2 -> time H=0,031250 / 2 =0,015625
' una X a una velocidad de I=120 tiene un tiempo de 0,015625 seg
' en la 1er linea de figuras..
' pero porlalineamas chica 37 a 45 seria mi Tick mas chico [TickChco]
' el tempo masrapido clasico es 208 pero usare 240 es lo maximo real sin componentes
' electronicos y un cantante...
Static Shared As Double TickPlay ''' =0.010416 '  seg para 60  relDur(45) tresillo de semigarrapatea ,. para I=240 sera /4=0,002604
Static Shared As Double TickChico'''=0.010416 '  seg para 60 relDur(45) tresillo  de semigarrapatea,.  para I=240 sera /4=0,002604
'' o sea el tresillo mas chjico sera de 20 mseg a 60bpm, y a 240bpm seran 5,20 milisegundos
TickPlay=(60/(tiempoPatron*PPQN))/FactortiempoPatron ''0,01041666666666666666666666666667
TickChico=TickPlay
Static shared As Double x3H = 0.0 , resta=0.0

' ambos Ticks deberin ser el  valor mas chico de la tabla y es tresillo de W 0.01041666

' " O "," P "," I "," L "," F "," E "," X "," H "," W ",   <-- la 8 es H
' I NEGRA, X SEMIFUSA, H GARRAPATEA,
'2.666666,1.333333,0.666666,0.333333,0.166666,0.083333,0.041666,[0.0208333] ,0.01041666, _ '37 45
' (*)  un tresillo toma dos negras y lo divide en 3 partes
'La figura musical que sigue a la garrapatea es la semigarrapatea. Ambas son figuras musicales en desuso.
'Explicación
'    La garrapatea o cuartifusa equivale a 1/128 de redonda.
'    La semigarrapatea equivale a 1/256 de redonda, es decir, a la mitad de una garrapatea.
'
'Las figuras musicales más usadas son: (7)
'Redonda, Blanca, Negra, Corchea, Semicorchea, Fusa, Semifusa.
' O SEA EL VALOR MAS CHICO USADO ES EL TRESILLO  DE X SEMIFUSA(0.06250) O SEA 0.041666
' Y CUANTOS DE ESOS EN UN A NEGRA? RESPECTO DE LA NEGRA UNA X ES 1/16, DOS DE ELLAS DIVIDIDO 3
' ES EL TRESILLO DE X O SEA 2/(16*3)= 1/48 DE LA NEGRA = 0.041666. ESTO PARA NEGRA=1 SEG
' O SEA TEMPO = 60. PARA UN TEMPO DE 240 TODO SERA 4 VECES MAS CHICO 0.041666/4= 0.01041666
' POR ESO TOMAMOS DOS VALORES MAS DE TEMPO MAS CHICOS PARA PODER TOCAR UNA SEMIFUSA A 240 DE TEMPO!!
' en ctrl-m frbo hascer una regla que parta de la nota en que estoy y tenga separaciones de 6
'--------------------------------------------------------------------------
' 96  x tresillo desemigarrapaea (0.01041666)= 1 seg  negra
' 48  x tresillo desemigarrapaea (0.01041666)= 0.5   corchea
' 24  x tresillo desemigarrapaea (0.01041666)= 0.25  semicorchea
' 12  x tresillo desemigarrapaea (0.01041666)= 0.125  fusa
'  6  x tresillo desemigarrapaea (0.01041666)= 0.0625 semifusa
'-----------------------------------------------------------------
'  3  x tresillo desemigarrapaea (0.01041666)= 0.03125  garrapatea
' 1.5 x tresillo desemigarrapaea (0.01041666)= 0.015625 semi garrapatea
' OBSERVACION SENCILLA EL INDICE DEL VCTOR ME DICE SI ES UN SILENCIO O NO!!
Dim Shared As float relDur (0 To 185) => {0, _    ' representan duraciones en segundos
4 ,2 , 1.0, 0.50,0.250,0.1250 ,0.06250,0.031250,0.0156250, _ ' 1 9
5 ,2.5,1.25,0.625,0.3125,0.15625,0.078125,0.0390625,0.01953125,_ ' 10 18
6 ,3 , 1.5, 0.75,0.375,0.1875 ,0.09375,0.046875,0.0234375, _ ' 19 27
7 ,3.5,1.75,0.875,0.4375,0.21875,0.109375,0.0546875,0.02734375, _ '28 36
2.666666,1.333333,0.666666,0.333333,0.166666,0.083333,0.041666,0.0208333,0.01041666, _ '37 45
4 ,2 , 1.0, 0.50,0.250,0.1250 ,0.06250,0.031250,0.0156250, _ ' 46 54
5 ,2.5,1.25,0.625,0.3125,0.15625,0.078125,0.0390625,0.01953125,_ ' 55 63
6 ,3 , 1.5, 0.75,0.375,0.1875 ,0.09375,0.046875,0.0234375, _ '  64 72
7 ,3.5,1.75,0.875,0.4375,0.21875,0.109375,0.0546875,0.02734375, _ ' 73 81
2.666666,1.333333,0.666666,0.333333,0.166666,0.083333,0.041666,0.0208333,0.01041666, _ '82 90
4 ,2 , 1.0, 0.50,0.250,0.1250 ,0.06250,0.031250,0.0156250, _ ' 91 99
5 ,2.5,1.25,0.625,0.3125,0.15625,0.078125,0.0390625,0.01953125,_ ' 100 108
6 ,3 , 1.5, 0.75,0.375,0.1875 ,0.09375,0.046875,0.0234375, _ ' 109 117
7 ,3.5,1.75,0.875,0.4375,0.21875,0.109375,0.0546875,0.02734375, _ ' 118 126
2.666666,1.333333,0.666666,0.333333,0.166666,0.083333,0.041666,0.0208333,0.01041666, _ ' 127 135
4 ,2 , 1.0, 0.50,0.250,0.1250 ,0.06250,0.031250,0.0156250, _ ' 136 144
5 ,2.5,1.25,0.625,0.3125,0.15625,0.078125,0.0390625,0.01953125,_ ' 145 153
6 ,3 , 1.5, 0.75,0.375,0.1875 ,0.09375,0.046875,0.0234375, _ ' 154 162
7 ,3.5,1.75,0.875,0.4375,0.21875,0.109375,0.0546875,0.02734375, _ '163 171
2.666666,1.333333,0.666666,0.333333,0.166666,0.083333,0.041666,0.0208333,0.01041666,0,0,0,0,0} '172 183

Dim Shared As Double durcla (1 To 45, 1 To 2) => { _
{0.01041666,45},_
{0.0156250,9},_
{0.01953125,18},_
{0.0208333,44},_
{0.0234375,27},_
{0.02734375,36},_
{0.031250,8},_
{0.0390625,17},_
{0.041666,43},_
{0.046875,26},_
{0.0546875,35},_
{0.06250,7},_
{0.078125,16},_
{0.083333,42},_
{0.09375,25},_
{0.109375,34},_
{0.1250,6},_
{0.15625,15},_
{0.166666,41},_
{0.1875,24},_
{0.21875,33},_
{0.250,5},_
{0.3125,14},_
{0.333333,40},_
{0.375,23},_
{0.4375,32},_
{0.50,4},_
{0.625,13},_
{0.666666,39},_
{0.75,22},_
{0.875,31},_
{1.0,3},_
{1.25,12},_
{1.333333,38},_
{1.5,21},_
{1.75,30},_
{2,2},_
{2.5,11},_
{2.666666,37},_
{3,20},_
{3.5,29},_
{4,1},_
{5,10} ,_
{6,19} ,_
{7,28}}



' DurXTick me da segun la duracion la cantidad de ticks o columnas
' MAS QUE DURXTICK ES CANTTICKS POR FIGURA
' LA DURACION EN TIEMPO SERA TICKUSUARIO*DURXTICK
' que dura al principio habra un On y en la columna final un OFF
' eso solo para las dur no ligadas, hasta la 90.
' si empieza con una ligada(i+) el off estara en la dur no ligada (L)
'redondeando...3w vale 1 -- 96 * 0,01041666 seg = 1 seg
' y 3w son 0,01041666 seg si negra = 1 seg en  tempo 60
' en tempo 60 una negra tiene 96 ticks, corchea 48, semi corchea 24, fusa 12, semifusa 6
' tal vez para mejor resolucion deberia tomar 192 ticks por negra o 128 es un buen numero
' con 96 ,, negra 96 , corchea 48. semicorecha 24, fusa 12, semifusa 6 , garrapatea 3
' con 128 ,,negra 128, corchea 64, semi corchea 32, fusa 16, semifusa 8, garrapatea 4.
' con 160 ,,negra 160, corchea 80, semi corchea 40, fusa 20, semifusa 10, garrapatea 5.
' con 192,, negra 192, corchea 96, semi corchea 48, fusa 24, semifusa 12, garrapatea 6
' con 480 ,,negra 240, corchea 120, semi corchea 60, fusa 30, semifusa 15, garrapatea 7.5 <- no va
' con 448 ,,negra 224, corchea 112, semi corchea 56, fusa 28, semifusa 14, garrapatea 7.
' con 256 ,,negra 256, corchea 128, semi corchea 64, fusa 32, semifusa 16, garrapatea 8.
' 1 seg es 1 mill useg..=> la cantidad de useg en cada tick para negra seria
' con 96 es 1 mill/96 -> 10416 useg por tick y la semifusa es 10416/16 = 651 useg, bastante
' a medida que aumentamos los ticks para la negra baja los useg para cada tick
' con 128 es 1 mill/128 = 7812 useg por tick y la semifusa es 7812/16= 488 useg
' la duracion de los ticks va bajando a medida que aumento el nro de ticks por negra y
' necesitaria muchas mas espacios en el eje X de Roll.. lo dejo como esta 96..
''' CAMBIAR DE 96 A 120 ? VAN A CRECER MUCHO LOS TAMAÑOS DE LOS ARCHIVOS SI CAMBIO A 120 O 480
'' DEBERIA USAR OTRO METODO DE ALMACENAMIENTO EN VECTOR Y EN DICO MUCHO LIO
Dim Shared As integer DurXTick (0 To 225) => {0, _  ' 0 cambiado a 1 9-05-2025
384, 192, 96 , 48, 24, 12, 6,  3,  2, _      ' 1  9
480, 240, 120, 60, 30, 15, 7,  4,  2, _     ' 10 18
576, 288, 144, 72, 36, 18, 9,  4,  2,_      ' 19 27
672, 336, 168, 84, 42, 21, 10, 5,  3, _     ' 28 36
256, 128, 64 , 32, 16, 8 , 4 , 2 , 1, _     ' 37 45 ---
384, 192, 96 , 48, 24, 12, 6,  3,  2, _      ' 46 54
480, 240, 120, 60, 30, 15, 7,  4,  2, _     ' 55 63
576, 288, 144, 72, 36, 18, 9,  4,  2, _     ' 64 72
672, 336, 168, 84, 42, 21, 10, 5,  3, _     ' 73 81
256, 128, 64 , 32, 16, 8 , 4 , 2 , 1, _     ' 82 90 ----
384, 192, 96 , 48, 24, 12, 6,  3,  2, _      ' 91 99
480, 240, 120, 60, 30, 15, 7,  4,  2, _     ' 100 108
576, 288, 144, 72, 36, 18, 9,  4,  2, _     ' 109 117
672, 336, 168, 84, 42, 21, 10, 5,  3, _     ' 118 126
256, 128, 64 , 32, 16, 8 , 4 , 2 , 1, _     ' 127 135 ---
384, 192, 96 , 48, 24, 12, 6,  3,  2, _      ' 136 144
480, 240, 120, 60, 30, 15, 7,  4,  2, _     ' 145 153
576, 288, 144, 72, 36, 18, 9,  4,  2, _     ' 154 162
672, 336, 168, 84, 42, 21, 10, 5,  3, _     ' 163 171
256, 128, 64 , 32, 16, 8 , 4 , 2 , 1, _     ' 182 180 ----
  0,   0,   0,  0,  0, 0 , 0 , 0 , 0, _     ' 181 189
  0,   0,   0,  0,  0, 0 , 0 , 0 , 0, _     ' 190 198  CUATRILLO
 76,  38,  19,  0,  9, 0 , 0 , 0 , 0, _     ' 199 207 (76.8, 38.4, 19.2, 9.6, 4.8, 2.4) QUINTILLO
  0,   0,   0,  0,  0, 0 , 0 , 0 , 0, _     '208 216
  0,   0,   0,  0,  0, 0 , 0 , 0 , 0 }      '218 225

''HARA FALTA VARIOS GRUPOS DE 36, PARA CUATRILLOS, QUINTILLOS, SEISILLOS
''QUINTILLO 
'' 380 (+4), 190 (+2) , 95 (+1) ,45(+3)    ,20(+4) , 10(+2) , 5(+1)
'' 76*4+77 , 38*3+39*2, 19*4+20 ,9*3+10+11 ,2*4+3*5, 2*3+3*2, 3*1+2*2 
'--------------------------------------------------------------------
'' Y SEPTILLOS NOTA, NOTA+, SNOTA, SNOTA+, O SEA 36*4=144 POSICIONES MAS
'' 180+144=  324 POSICIONES
' 96 son 1 seg para negra=60 entonces el tick valdra 1/96=10.41666666 mseg es 3W
' el mas chico son 1 parte o sea 10,41 mseg!! son e ldoble de los 5 mseg que usaba!
' entonces una negra abarcara 96 columnas
' a t=60 cols en 15 min = 15*60*96= 86400 columnas!
' a t=120 cols en 15 min = 15*60*96*2= 172800 columnas!
' a t=240 cols en 15min = 86400*4= 345600 columnas o posiciones
' a t=208 cols en 15min = 86400*208/60=299520 <=== este ser el tamqño del vector!!!
Const NO=0 ''ESTA CONSTANTE ESTA DUPLICADA Y EL COMPILADOR NO SE DA CUENTA JAJAJAJA
' ME DA ERROR EN EL USO DE LOS SIGUIENTES NO,,,, MAL EL COMPILADOR AMBOS DEC SON INCLUDE
' Y ROLLDEC ESTA ANTES QUE ESTE... CHANNN
Dim Shared As Integer  portin, numero, numeroFrac,cambioescala=0
Dim Shared As Integer portout=0
Dim Shared As Double numfloat =0
Static Shared As string listout(), listin ()
Static Shared As integer listoutAbierto(), listinAbierto (),listoutCreado(), listinCreado ()
Dim Shared As String *2  listCanal(1 To 16) => {" 1"," 2"," 3"," 4"," 5"," 6"," 7"," 8"," 9","10","11","12","13","14","15","16"}


Dim Shared As String * 1 cifra
Dim Shared As String  digito, digitoFrac

'----------------------------
' PLAY ALL NEW
Declare Function QCompare Cdecl (Byval e1 As Any Ptr, Byval e2 As Any Ptr) As Integer
Type Re   ' de relaciones
     ordRelDur As Integer ' orden de reldur ascendente
     relDur As Double ' durcion relativa a la negra
     Dur As Integer   ' nuemrcion de figura
     SonyLiga As Integer
End Type
'en vec debo agregar la nota piano
Type vec
     tiempoFigura    As Integer
     tiempoFiguraOld As Integer
     audio           As Integer ' 0 silencio, 1 o >0 suena
     audioOld        As Integer ' 0 silencio no audio > 0 suena old o anterior..
     DUR             As Integer 'DUR
     notapiano       As Integer ' del piano real
     notapianoOld    As Integer
     liga            As Integer
     ligaold         As Integer
     i1              As Integer
     i1old           As Integer
     old_time        As Integer
     old_timeold     As Integer
     inst            As Integer
     canal           As Integer
     port            As Integer
     pista           As Integer
     vol             As Integer
     onoff           As Integer  '2 on, 1 off
End Type
Static Shared pasoCol (0 To 384) As vec


Declare Sub noteon     ( note As UByte, vel As UByte,canal As UByte,portsal As UByte,i1 As Integer,NroEventoPista As Integer )
Declare Sub noteSimple     ( pasoCol() As vec, cntold As Integer, vel As UByte,canal As UByte,tiempoDur As Double,velpos As Integer)
'Declare Sub AcordeIguales ( pasoCol() As vec,cnt As UByte,cntold As UByte, vel As UByte,canal As UByte,tiempoDur As double)
'Declare Sub AcordeOffIguales     ( pasoCol() As vec, cnt As UByte,cntold As UByte, canal As UByte)
'Declare Sub AcordeDistintos ( pasoCol() As vec,cnt As UByte,cntold As UByte, vel As UByte, canal As UByte,tiempoDur As double)
'Declare Sub AcordeOffDistintos     ( pasoCol() As vec , cnt As UByte,cntold As UByte, canal As UByte,tiempoDur As Double)
'Declare Sub AcordeOnDistintos     ( pasoCol() As vec , cnt As UByte, cntold As UByte, vel As UByte,canal As UByte,tiempoDUR As Double)
'Declare Sub AcordeOnIguales ( pasoCol() As vec , cnt As UByte, cntold As UByte, vel As UByte,canal As UByte,tiempoDUR As double)
Declare Function vol (dura As UByte, vel As UByte) As ubyte
Declare sub noteoff( note As UByte, vel As UByte,canal As UByte,portsal As UByte,i1 As Integer,NroEventoPista As Integer )
Declare Sub limpiarLigaduras(cnt As UByte,pasoCol() As vec)
Dim Shared As Integer ligaglobal=0 ', ligaglobalc (1 To 32)
'Relacion de nR indice de Roll, con nsE semitono, para evitar calculos.
Dim Shared As integer relnRnE(0 To 132) => { _  ' notapiano real vs nota ..semitono
12,11,10,9,8,7,6,5,4,3,2,1,12,11,10,9,8,7,6,5,4,3,2,1,12,11,10,9,8,7,6,5,4,3,2,1, _
12,11,10,9,8,7,6,5,4,3,2,1,12,11,10,9,8,7,6,5,4,3,2,1,12,11,10,9,8,7,6,5,4,3,2,1, _
12,11,10,9,8,7,6,5,4,3,2,1,12,11,10,9,8,7,6,5,4,3,2,1,12,11,10,9,8,7,6,5,4,3,2,1, _
12,11,10,9,8,7,6,5,4,3,2,1,12,11,10,9,8,7,6,5,4,3,2,1 }

Static Shared indiceaudio (0 To 384) As Integer
Type PGE  ' parametros guia escala
     tipoescala As Integer
     notaescala As Integer
     alteracion As Integer ' 3=sos, 2 bem
     posicion   As Integer
End Type

Dim Shared guiaEscala  (1 To 100) As PGE ' suponemos  100 cambios de escala en una pista
' en la posicion 1 se cargará la escala leida de la pista al inicio
' la escal debe guarar los 3 parametros Tipo escala , notaescala y alteracion en un principio basico
Type partesdura
     As UByte nota
     As UByte dura
     As UByte onoff ' on 1, off 0
     As UByte velmidi
     As UByte nRk
End Type

Dim Shared  duras(1 To 24, 1 To 3) As partesdura
Dim Shared duramidi (1 To 3) As UByte
Dim Shared As UByte velmidi=0
' duras (x,y) , (x) las notas que pueden almacenarse de un acorde 12 (on+off)
' (y) las 3 duraciones como max ligadas para cada nota.
Dim Shared filtro As UByte=0
Dim Shared As UByte nacordeon (1 To 10),nacordeoff (1 To 10),naco=0,naco2=0
Dim Shared As Integer posiacorde=0, tic=0,disparo=0
Declare Function FiguraEquivalente(DURk As Double) As UByte
Dim Shared As Integer contcode=0,metronomo_si,sonidopista_si, metronomoPistas_si

Type notacallback
     As UByte nota
     As UByte dato1
     As UByte vel
     As Double durk
     As Integer partes
End Type
Dim Shared  As notacallback notamidi ( 1 To 24) ' uao wn ROllCallback
Dim Shared  As Double  durafig(1 To 24)
Type midicod Field=1
     As UByte modo ' dato1
     As UByte nota ' dato2
     As UByte  vel ' dato3
     As Integer partes
End Type

ReDim Shared CargaIn ( 1 To 84000) As midicod '  
''ReDim Shared MultiCargaIn ( 1 To 576000) As midicod

ReDim Shared MultiCargaIn ( 1 To 84000, 0 To 15)  As midicod

'si 1 negra=I tarda 1 seg tiempo =60 segundos para 60 negras
'tiempo 300, por ejemplo de negras seria, tengo 300 negras en 1 minuto
' si  quiero 30 min -> 300*30= 9000 negras en 30 minutos.
'' para ir a semicorcheas x4 => 36000  en 30 minutos
'' para un solo canal. Si quiero 16 canales seria 36000*16=576000 ticks 
''una secuecnia no pude ser todo fusa o semifusa o semicorchea
'' debe haber un promedio entre cantidad de negras corcheas semicorcheas fusas
'' semi fusas y tresillos. el minimo de ticks es para negras -> 9000
'' para semicorcheas 576000, fusas el doble 1152000 y semifusas 2304000
'' voy a usar 576000 que seria 16 canales de 30 min llenos de semicorcheas
'' com ohabra muchas negras o corches eso dara el espacio para fusas y semifusas 
' una opera puede llegar a 15 o 20 minutos, como tope pondremos 30 minutos
'''Redim shared CargaInRoll ( 1 To 384000) As midicod

