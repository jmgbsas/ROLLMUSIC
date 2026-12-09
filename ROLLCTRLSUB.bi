'''-///////////// RUTINAS DE VENTANA PRINCIPAL ROLLCONTROL //////// mo ver a control
''' empezamos a estructurar un poco .....06- marzo 2024

Sub LLAMA_GRABAR_ROLL(RESPALDO As String, ByRef intentos As integer)
       Print #1," nombre,  ANTES DE LLAMAR GRABARROLL " ;nombre
     Dim  As Integer errorgrabr=3,length=0
     ' MODELITO DE MANEJO DE ERROR ESTUPIDO DE  ARCHIVO PELOTUDO JAJAJ
     'en general requiere dos intentos para grabar, sino deja el archivo vacio un plomo de mierda
     ' el errorgrabar no sirve de nada porque puede venir en 0 pero el archivo vacio
     Do
          intentos=intentos +1
          If intentos > 5  Or length > 0 Then ' 5 INTENTOS MAXIMO
               Exit Do
          Else
               errorgrabr= GrabarRoll (RESPALDO)
               length = FileLen(nombre)
               Print #1,"tamaño archivo ",length
               
          End If
          
          
          
          ' no el undo dolo se debe borrar al ahcer nuevo creo
     Loop
     Print #1,"NUMERO DE INTENTOS AL GRABAR ROLL "; intentos -1
     Print #1,"error final "; errorgrabr
     Print #1,"tamaño archivo ",length
     
     
     
End Sub
Sub CTRL1003 ()
     '' NOSE USA
     Dim As String nombreg
     If nombre = "" Then
          nombreg = OpenFileRequester("","","Roll files (*.roll, *.rtk)"+Chr(0) +"*.roll;*.rtk"+Chr(0), OFN_CREATEPROMPT)
          Sleep 100
          If nombreg = "" Then
               Exit SUB
          Else
               nombre=nombreg
          End If
     End If
     nombre=nombreg
     '' GrabarRoll()
     If intentos=0 Then
          LLAMA_GRABAR_ROLL("",intentos)
     End If
     Sleep 1000,1
     intentos=0
End Sub

Sub CTRL10031 ()
     ' NO SE USA
     Dim As String nombreg
     If nombre = "" Then
          nombreg = OpenFileRequester("","","Roll files (*.roll, *.rtk)"+Chr(0) +"*.roll;*.rtk"+Chr(0), OFN_CREATEPROMPT)
          Sleep 100
          If nombreg = "" Then
               Exit SUB
          Else
               nombre=nombreg
          End If
     End If
     ''''GrabarRoll()
     If intentos=0 Then
          LLAMA_GRABAR_ROLL("",intentos)
     End If
     Sleep 1000,1
     intentos=0
End Sub

Sub CTRL100610061 (hMessages As hmenu ,  CALLDESDE As STRING )
     If EventNumber = 10061  Or CALLDESDE="10064" Then
          ' habiliatmos 2.1 y 2.2
          SetStateMenu(hmessages,10062,0)
          SetStateMenu(hmessages,10063,0)
          'si uso dos veces 10061 no funciona la segunda no carga nada,,,
          ' compruebo si roll dependiente esta funcionando
          If  EstaBarriendoPenta=0 Then
               ' no funciona dejo habilitado 10061 carga de roll grafico
               ' dependiente de control..sol ose puede cargar una vez
          Else
               'funciona debo deshabilitar CARGA DE OTRO ROLL GRAFICO DEPENDIENTE
               ' SEGUIRA USANDO EL MISMO
               SetStateMenu(hmessages,10062,1)
          End If
     End If
     nombre=""
     ROLLCARGADO=FALSE 'NINGUN ARCHIVO ROLL CARGADO
     Sleep 20
     ' resetea todo para limpiar y cargar cancion
     If NombreCancion > "" And cargaCancion=NO_CARGAR_PUEDE_DIBUJAR Then
          If CerrarGraficodesdeCtrl=0 Then
               CerrarGraficodesdeCtrl=1
               Sleep 20
               CerrarGraficodesdeCtrl=0
          End If
          
          NombreCancion = ""
          param.encancion=SIN_CANCION
          ResetAllListBox(3)
          For i As Integer = 1 To Tope
               CheckBox_SetCheck(cbxnum(i),0)
          Next i
          Resetear ()
          cargarDirectorioCancion(NombreCancion)
          
          CANCIONCARGADA=FALSE
          NADACARGADO=TRUE
          ntk=0
          If Tope >0 Then ' tenia datos se supone q pudo abrir Roll y abrirRoll=0
               CargarPistasEnCancion ()
               clickpista=SI
               cargariniciotxt(NombreCancion, CANCION)
               RecalCompas(ritmo)
               abrirRoll=EVITAR_LLAMAR_ROLLLOOP_DE_NUEVO
               terminar=NO_TERMINAR_BARRE_PANTALLA
               CANCIONCARGADA = TRUE
               clickpista=SI 'abre tab una sola vez seposiciona en psita 1
               If tope=0 Then  ' directorio fallido
                    NombreCancion = ""
                    CANCIONCARGADA = FALSE
                    cargacancion=NO_CARGAR_PUEDE_DIBUJAR
                    param.encancion=SIN_CANCION
                    abrirRoll=CARGAR_MAS_PISTAS_O_CANCION ' roll ya esta abierto abre mas abajo
               Else
                    cargacancion=CARGAR_NO_PUEDE_DIBUJAR
                    param.encancion=CON_CANCION
                    abrirRoll=EVITAR_LLAMAR_ROLLLOOP_DE_NUEVO ' para evitar que abra rolloop de nuevo
               End If
               
          Else
               ' si Tope=0 no cargo nada ni abrio roll posiblemente
               NombreCancion = "" ' serai como una carga inicial...
               cargaCancion=CARGAR_NO_PUEDE_DIBUJAR
               abrirRoll=NO_CARGAR ' para que abra rolloop nunca abrio tal vez
          End If
          CerrarGraficodesdeCtrl=0
     End If
     If CALLDESDE="10064" Then
          abrirRoll=CARGAR_MAS_PISTAS_O_CANCION
     End If
     If NombreCancion = "" Then
          Print #1,"entro por no hay nombrecancion ok"
          nombre=""
          ntk=0
          ' pistacreada=0
          CANCIONCARGADA=FALSE
          NADACARGADO=TRUE
          ' toma solo el nombre y path de la cancion no carga las pistas todavia
          cargarDirectorioCancion(NombreCancion)
           If NombreCancion="" Then  
              Exit Sub 
            EndIf
          param.encancion=CON_CANCION
          Print #1," abrirRoll ";abrirRoll
          If abrirRoll=CARGAR_MAS_PISTAS_O_CANCION Then ' ver rollloop roll esta cargado vengo a cargar cancion de nuevo
               ' por ejemplo tenia solo un roll abierto
               param.encancion=SIN_CANCION
               ResetAllListBox(PISTASROLL)
               Resetear ()
               Print #1,"QUE PASA QUE NO SIGUE 1"
               CargarPistasEnCancion () 'devuelve tope global
               ' no se si ponerla aca vermos en futuro al eliminar globales
               ' por ahora no. Globales hace la vida mas facil al principio...
               ' las usas en otro modulo con el mismo nombre, sino un declare SUB O FUNC
               ' en realidad es UNA GLOBAL, A MI QUE NO ME DIGAN Y AL PEDO LOS CALL
               ' A FUNCIONES DA RETARDO PEQUEÑO PERO RETARDO EN FIN...ACA OPTIMIZAMOS
               'VELOCIDAD ANTE ESTRUCTURACION BONITA JAJAJA
               CANCIONCARGADA = TRUE
               RecalCompas(ritmo)
               cargariniciotxt(NombreCancion, CANCION)
               clickpista=SI 'abre tab una sola vez seposiciona en psita 1
               If tope=0 Then
                    NombreCancion = "" ' directorio fallido
               End If
               
          End If
     End If
     
     
     
End Sub

Sub CTRL10062 (hmessages As hmenu)
     Print #1, "entro por CTRL1062 NOMBRECANCION TITULOSTK(0) ", NombreCancion, titulosTk(0)
     If NombreCancion > ""  Then
          EstaBarriendoPenta=1
          threadloop= ThreadCreate (@RollLoop,CPtr(Any Ptr, p1))
''SetThreadPriority(threadloop , THREAD_PRIORITY_ABOVE_NORMAL) 'nuevo
          Print #1,"CARGO ROLL PARA cancion sin roll"
          ' ES TAN RAPIDO QUE PARECE EJECUTA DOS VECES EL 10062
          ' AL DEBUGUEAR NO LOA HACE ERGO PONEMOS UN RETARDO 0,1 SEG
          Sleep 100
     End If
     'No se puede cargar otro roll dependiente ,,,
     SetStateMenu(hmessages,10062,1)
     ' pero deberia poder cargar otor directorio sin roll??
     SetStateMenu(hmessages,10061,0)
     
End Sub

Sub CTRL10063()
     ' esta rutina no se usa mas, ahora se entra por menu archivo
     Print #1, "entro por CTRL10063 NOMBRECANCION TITULOSTK(0) ", NombreCancion, titulosTk(0)
     If NombreCancion > "" Then
          usarmarcoins=4
          Shell (" start RollMusic.exe "+ Str(desde)+" "+ Str(hasta) + _
          " Track_"+Str(desde)+"_"+Str(hasta) + " "+ _
          Str(instru) + " " +Str(pid1) + " "+ Str(usarmarcoins) + " " + _
          Str (NombreCancion))   ' @JMG
          Print #1,"Cargo Cancion en un roll grafico externo"
          
          
     End If
     
     
     
End Sub

Sub CTRL1007()
     If CANCIONCARGADA =True  Then
          Dim As String nombreg
          ROLLCARGADO=False
          NADACARGADO=FALSE
          If NombreCancion > ""  Then
               GrabarCancion()
          End If
          MenuNew=MENU_INICIAL
          cierroedit= 0
          carga=1
          
     End If
     
     
End Sub

Sub CTRL10075 ()
     
     ROLLCARGADO=False
     Dim As String nombreg
     nombreg = OpenFileRequester("","","Roll files (*.roll, *.rtk)"+Chr(0)+"*.roll;*.rtk"+Chr(0), OFN_CREATEPROMPT)
     Sleep 100
     ' viva rusia lo hace sencillo....al win api..
     
     If nombreg = "" Then
          Exit Sub
     Else
          nombre=nombreg
     End If
     
     
     
End Sub

Sub CTRL1010(ByRef salida As INTEGER)
     ROLLCARGADO=False
     TRACKCARGADO=FALSE
     Dim As String nombreg
     nombreg = OpenFileRequester("","","Roll files (*.roll, *.rtk)"+Chr(0)+"*.roll;*.rtk"+Chr(0),OFN_CREATEPROMPT)
     Sleep 100
     If nombreg = "" Then
          Print #1,"exit select por nombreg vacio "
          salida=1
          Exit Sub
     Else
          nombre=nombreg ' tiene el path de navegacion con o sin numeros[]
     End If
     If NombreCancion > ""  Then
          ImportarPistaExterna(nombre) ' estoy en cancion importando  una pista rtk
     End If
     'MenuNew=0
     'carga=1
     
End Sub

Sub CTRL1012 (ByRef SALIDA As Integer)
     Print #1,"//////////////////////////////////////////////////////////////////////////"
     Print #1,"             EN CTRL1012"
     Print #1,"//////////////////////////////////////////////////////////////////////////"
     FILEFLUSH(-1)
     ROLLCARGADO=FALSE
     Dim As String nombreg
     If nombre = "" And NombreCancion = "" Then
          nombreg = OpenFileRequester("","","Roll files (*.roll, *.rtk)"+Chr(0) +"*.roll;*.rtk"+Chr(0), OFN_CREATEPROMPT)
          Sleep 100
          If nombreg = "" Then
               Print #1,"exit select por nombreg vacio "
               SALIDA=1
               Exit Sub
          Else
               nombre=nombreg
          End If
     End If
     Print #1,"CTRL1012 NombreCancion ",NombreCancion
     If NombreCancion > ""  Then
          CANCIONCARGADA =TRUE
          cargaCancion=NO_CARGAR_PUEDE_DIBUJAR
          FILEFLUSH(-1)
          GrabarCopiadePista() ' estoy en cancion copiando una pista desde otra pista
     End If
     MenuNew=MENU_INICIAL
     cierroedit= 0
     carga=1
     
     
End Sub


Sub CTRL1015 ()
     ' preparamos para grabar laS pistaS por cambios
     ' graba solo le falta el path
     Dim As Integer  pis=0, K=0
     For k=1 To 32 ' pistas ejec de grabaciondesde teclado
          If CheckBox_GetCheck( cbxgrab(k))= 1 Then
               pis=k
               
               ReDim  toc.trk(1 To tocaparam(pis).maxpos)
               
               Print #1,"----------datos almacenados en toc()-------------pista midiin----> ",pis
               Print #1,"tocaparam(pis).maxpos),ntoca ",tocaparam(pis).maxpos, pis
               
               For j As Integer =1 To   tocaparam(pis).maxpos
                    toc.trk(j).modo=Toca(pis).trk(j).modo
                    toc.trk(j).nota=Toca(pis).trk(j).nota
                    toc.trk(j).vel=Toca(pis).trk(j).vel
                    '        Print #1, toc(j).modo;" ";toc(j).nota;" ";toc(j).vel
               Next j
               
               Dim tocap As ejecparam = tocaparam(pis)
               Dim tocap2 As ejecparam2 = tocaparam2(pis)
               
               '                Print #1,"PARAMETROS EJEC nombre " ,pgmidi.tocap.nombre
               '                Print #1,"PARAMETROS EJEC maxpos " ,pgmidi.tocap.maxpos
               '                Print #1,"PARAMETROS EJEC orden "  ,pgmidi.tocap.orden
               '                Print #1,"PARAMETROS EJEC delta "  ,pgmidi.tocap.delta
               '                Print #1,"PARAMETROS EJEC portout ",pgmidi.tocap.portout
               '                Print #1,"PARAMETROS EJEC patch "  ,pgmidi.tocap.patch
               '                Print #1,"PARAMETROS EJEC canal "  ,pgmidi.tocap.canal
               ' ntkp global
               ntkp=pis
               
               ' aca es diferente el chequeo me da el nro de la pista, en este caso =eje
               pgmidi.toc=toc
               'pgmidi.tocatope = tocatope
               pgmidi.tocap = tocap
               pgmidi.tocap2 = tocap2
               'threadGrabamidi=@pgmidi
               
               
               GrabarMidiIn(pgmidi,pis)  ' POR 1015
               '''  ThreadCreate (@GrabarMidiIn,CPtr(Any Ptr, threadGrabamidi))
               
          End If
     Next k
     
     grabariniciotxt (NombreCancion,EJECUCION)
End Sub

Sub cargariniciotxt(lugar As String, ejecutar As UByte)
     'carga estado de sonido, mudo no, o ejecutando si, de los archivos de ejecucion
     ' no los puse en los parámetros me olvidé, no pienso cambiar todo...
     ' ademas esta bueno poder configurar desde afuera como texto
     ' tal vez lo agregue a la cancion, pero ya tiene todo dentro del archivo
     
     Dim As Integer arch
     Dim As String  estado
     Var ini=16
     Print #1,lugar
     If  Open (lugar+"\inicio.txt" For Input As #ini) <> 0 Then
          Print #1,"No se puede leer inicio.txt"
          Exit Sub
     End If
     
     If ejecutar=EJECUCION Then
          Do while Not Eof(ini)
               Input #ini, arch, estado
               Print #1, arch, estado
               If LCase(estado) = "si"  Then
                    CheckBox_SetCheck (cbxejec(arch),1)
               End If
               If LCase(estado) = "no" Then
                    CheckBox_SetCheck (cbxejec(arch),0)
               End If
               If LCase(estado) = "tiempopatronejec" then
                    tiempoPatronEjec=arch
               End If
               If LCase(estado) = "maxpos" Or LCase(estado)="maxgrb"  Then ''' decia "maxgrb"
                    maxgrb=arch
                    maxcarga=arch
                    maxpos=arch
               End If
               
          Loop
          
          
          Close ini
     End If
     
     If ejecutar=CANCION Then
          Print #1,"entro a cancion en cargar inicio "
          Do while Not Eof(ini)
               Input #ini, arch, estado
               Print #1, arch, estado
               If LCase(estado) = "si"  Then
                    CheckBox_SetCheck (cbxnum(arch),1)
               End If
               If LCase(estado) = "no" Then
                    CheckBox_SetCheck (cbxnum(arch),0)
               End If
               If LCase(estado) = "tiempopatronejec" then
                    tiempoPatronEjec=arch
               End If
               If LCase(estado) = "maxpos" then
                    maxposTope=arch
                    ''Maxpos=maxposTope 13-05-2026 en el archivo son distintos deboigualarlos
                    '' durante la edicion o en la carga
               End If
               
          Loop
          
          
          Close ini
     End If
     
End Sub
'------------
Sub grabariniciotxt(lugar As String, ejecutar As UByte)
     'carga estado de sonido, mudo no, o ejecutando si, de los archivos de ejecucion
     ' no los puse en los parámetros me olvidé, no pienso cambiar todo...
     ' ademas esta bueno poder configurar desde afuera como texto
     ' tal vez lo agregue a la cancion, pero ya tiene todo dentro del archivo
     ' guarda la ultima seleccion S de las pistas al dar Play con boton verde de ejecuciones
     Dim As Integer arch,i1
     Dim As String  estado
     Var ini=17
     'si lugar o nombre cancion es vacio graba en el directorio corriente
     
     Print #1,"grabariniciotxt ", lugar
     If Open (lugar+"\inicio.txt" For Output As #ini ) <> 0 Then
          Print #1,"No se puede escribir en inicio.txt "
          Exit Sub
     End If
     If ejecutar=EJECUCION Then
          
          For i1=1 To tocatope
               
               If   CheckBox_getCheck (cbxejec(i1)) = 1 Then
                    estado="si"
               End If
               If   CheckBox_getCheck (cbxejec(i1)) = 0 Then
                    estado="no"
               End If
               
               Print #ini, i1;",";estado
          Next i1
          Print #ini, tiempoPatronEjec; ","; "tiempoPatronEjec"
          If maxposTope > maxgrb Then maxgrb=maxposTope
          Print #ini, maxgrb;","; "maxgrb"  ' maxgrb es para ejecuciones, maxpos para rtk
     End If
     
     If ejecutar=CANCION Then
          
          For i1=1 To tope
               
               If   CheckBox_getCheck (cbxnum(i1)) = 1 Then
                    estado="si"
               End If
               If   CheckBox_getCheck (cbxnum(i1)) = 0 Then
                    estado="no"
               End If
               
               Print #ini, i1;",";estado
          Next i1
          Print #ini, tiempoPatronEjec; ","; "tiempoPatronEjec"
          Print #ini, maxposTope;","; "Maxpos"
          
     End If
     FileFlush (ini)
     Close #ini
     
End Sub

'--------------------------


Sub CTRL1016 (ByRef lugar As String) 'CARGAR MIDI-IN PISTAS DE EJECUCION
     Print #1,"1 ctrl1016 lugar DirEjecSinBarra ",lugar, DirEjecSinBarra
     
     Dim As String nombrea,myfil,nameCurDir
     ' print #1,"EN Cargar midi-in nombre ",DirEjecSinBarra
     ResetAllListBox(PISTASEJECUCIONES)
     ' vamos a poner directoriso distintos como pense en el principio para ejec y rtk con su inicio.txt
     ' correspondiente como esta programado
     
     nameCurDir = CurDir()
     
     ' esta es de window9 del ruso, los flags estan bien documentados
     '' PROBAR FileListBoxItem !!!
     If lugar = "" Then
          lugar=ShellFolder("SELECCION DE CARPETA", nameCurDir, BIF_RETURNONLYFSDIRS Or BIF_USENEWUI)
          DirEjecSinBarra=lugar
     End If
     If lugar = "" And DirEjecSinBarra <> "" Then
          lugar=DirEjecSinBarra 'volver  a cargar ejecs sin  cancion por borrado de alguna pista
     End If
     If lugar = "" Then
          Exit Sub
     End If
     'NTKP ES UNA SALIDA DE LA SUB
     Print #1,"3 ctrl1016 lugar DirEjecSinBarra ",lugar, DirEjecSinBarra
     Dim As Integer version
     CargarPistasEjec lugar, TopeEjec,version
     versionEJEC=version
     '' EJECCARGADA quedo en true en la sub CargarPistasEjec
     Dim j As integer
     For  j=1 To TopeEjec
          If tocaparam(j).nombre > "" Then
               'nombre debe estar sin extension,las ejecuciones tienen un orden estricto
               ' vamos a tenerque igualar la cantidad de ticks en todas las pistas de modo
               ' que el ordende las pistas sea indistinto,elnumero de la pista ejec esta ensu archivo
               'veremos si funciona cualqueira sea el orden en el disco alcargar se ordenara por
               ' ese numero Toca().orden,si funciona tal vez loaplicariamos a roll (mucho trabajo porahora queda asi)
               
               ntoca=j
               pmEj(j).portout=tocaparam(j).portout
               pmEj(j).MaxPos=tocaparam(j).maxpos
               pmEj(j).portin=tocaparam(j).portin
               pmEj(j).patch=tocaparam(j).patch
               pmEj(j).canalsalida=tocaparam(j).canal
               pmEj(j).canalentrada=tocaparam(j).canalent
               
               abrirPortoutEjec(j)
               '-----------------06-06-2022 fin
          End If
     Next j
     ntoca=TopeEjec
     tocatope=TopeEjec ' TopeEjec aca es el tope maxi, no la variable dinamica
     GrabarEjec=0
     cargariniciotxt(lugar, EJECUCION) 'para guardar que pista ejec se escucha y cual no
     
     Print #1,"4 ctrl1016 lugar DirEjecSinBarra ",lugar, DirEjecSinBarra
     
End Sub
'--------------------------------
Sub CTRL10165 (ByRef lugar As String, funcion As String) 'CARGAR UNA SOLA PISTA DE EJECUCION
     If ubiejec > 0  Then
          Dim i1 As Integer
          i1=InStrRev(Command(0), "\")
          DirEjecSinBarra=Mid(Command(0),1,i1-1)
     End If
     
     Print #1,"1 ctrl10165 lugar DirEjecSinBarra ", lugar , DirEjecSinBarra
     If funcion ="ONLINE" Then
          Dim As String nombrea,myfil
          lugar = CurDir()
          If lugar = "" Then
               Exit Sub
          End If
     End If
     'NTKP ES UNA SALIDA DE LA SUB la global
     Print #1,"3 ctrl10165 lugar " , lugar
     
     Dim As Integer version
     CargarUnaEjec lugar, TopeEjec, version
     versionEJEC=version
     '' EJECCARGADA quedo en true en la sub CargarPistasEjec
     Dim j As integer
     j=TopeEjec
     If tocaparam(j).nombre > "" Then
          'nombre debe estar sin extension,
          ' elnumero de la pista ejec esta ensu archivo (ya no creo)
          'veremos si funciona cualqueira sea el orden en el disco alcargar se ordenara por
          ' ese numero Toca().orden,si funciona tal vez loaplicariamos a roll (mucho trabajo porahora queda asi)
          
          ntoca=j
          pmEj(j).portout=tocaparam(j).portout
          pmEj(j).MaxPos=tocaparam(j).maxpos
          pmEj(j).portin=tocaparam(j).portin
          pmEj(j).patch=tocaparam(j).patch
          pmEj(j).canalsalida=tocaparam(j).canal
          pmEj(j).canalentrada=tocaparam(j).canalent
          
          abrirPortoutEjec(j)
     End If
     
     ntoca=TopeEjec
     tocatope=TopeEjec ' TopeEjec aca es el tope maxi, no la variable dinamica
     GrabarEjec=0
     
     
End Sub

Sub CTRL10166 ()
' BUSCAR CUAL O CUALES TIENE SELECCIONADO LA 'S' PARA BORRAR
' DEDUCIR EL INDICE Y EN UN FOR A ESOS BORRARLOS DE TODOS LOS VECTORES
' AL CARGAR UN NUEVO ESJEC ELEGIR EL PRIMERO SIN USAR O BORRADO
Dim As ejecparam    vacio1''se supone vacio
Dim As ejecparam2  vacio2' vacio
Dim As rangoOct    vacio3
Dim As vivo  vaciovivo
 
toc = vaciovivo
'''Toca(ntoca)  = vaciovivo

For  Ix As UByte =1 To tocatope
          If  CheckBox_GetCheck( cbxejec(Ix))= 1 Then
               tocaparam(Ix)=vacio1
               tocaparam2(Ix)=vacio2
               pmEj(Ix)=vacio3
               Toca(Ix)  = vaciovivo
               Exit For  ' termina con el 1er seleccionado solo se toma 1 sola accion
          EndIf
Next  Ix  
'CALCULO MAXGRB QUE QUEDA
maxgrb=0
For  Ix As UByte =1 To tocatope
          If  maxgrb < tocaparam(Ix).MaxPos  Then
              maxgrb=tocaparam(Ix).MaxPos
          EndIf
Next  Ix  
maxcarga=maxgrb

Print #1," DESPUESDE BORRAR MAXGRB ";maxgrb       
End Sub

'-------------------------------
Sub CTRL1040 () ' <========== seleccion de instrumento por orden Alfabetico
     
     selInstORdenAlfa (instru, "ROLL", ntk)
     If CANCIONCARGADA =TRUE  Then
     Else
          'midisal = midiout(portout)
          ntk=0
     End If
     portsal=pmTk(ntk).portout
     pmTk(ntk).patch=CUByte(instru)
     ' los canales van de 0 a 15 (1 a 16) no se si en todos los dispositivos
     ' van de 0 a 15 o en alguno de 1 a 16 opto por 0 a 15
     ''  If pmTk(ntk).canalsalida > 0 Then
     '      ChangeProgram ( CUByte (instru) , pmTk(ntk).canalsalida,portsal) ' habilito de neuvo 13-02-2022 ï¿½
     ''  EndIf
     If instru=0 Then instru=1 EndIf
     pmTk(0).patch=CUByte(instru)
     pmTk(ntk).patch=CUByte(instru)
     ' grabar la pistacomo en 1011
     Print #1, "CTRL1040 Grabando inst a disco pista con GrabarRollaTrack(0) ",nombre
     Dim As String nombreg
     If (CANCIONCARGADA =TRUE Or TRACKCARGADO =TRUE) And ROLLCARGADO=FALSE Then
          NADACARGADO=FALSE
          If NombreCancion > ""  And MAxPos > 2 Then
               GrabarRollaTrack(0,0,"grabartrkcancion")
          End If
     Else
          If MaxPos > 2  And ROLLCARGADO  Then
               Print #1," nombre, nombreg ANTES DE LLAMAR GRABARROLL " ;nombre,nombreg
               
               ''''GrabarRoll () ' graba roll en edicion, borro todo el undo¿?
               If intentos=0 Then
                    LLAMA_GRABAR_ROLL("",intentos)
               End If
               Sleep 1000,1
               intentos=0
               ' no el undo dolo se debe borrar al ahcer nuevo creo
          End If
     End If
     
     
     MenuNew=MENU_INICIAL
     cierroedit= 0
     carga=1
     
     
End Sub

Sub CTRL1050 () ' <=========== seleccion de instrumento por orden Numerico
     
     /'
     selInstORdenNum (instru)
     If CANCIONCARGADA =TRUE Then
     Else
     ' midisal = midiout(portout)
     ntk=0
     End If
     ' no se cuadno funciona esto  si midisal y canal tienen valores
     ' la seleccion de instrumento se ahce tanto par auna pista aislada como no
     portsal=pmTk(ntk).portout
     '         If pmTk(ntk).canalsalida > 0 Then
     '         ChangeProgram ( CUByte (instru) , pmTk(ntk).canalsalida,portsal) ' habilito de nuevo
     '        EndIf
     
     Roll.trk(1,NA).inst= CUByte(instru)
     Track(ntk).trk(1,1).nnn =CUByte(instru)
     ' grabar el track
     '         print #1, "Click Grabando inst a disco pista con GrabarRollaTrack(0) ",nombre
     Dim As String nombreg
     
     If CANCIONCARGADA =TRUE  Or TRACKCARGADO =TRUE Then
     If NombreCancion > ""  And MAxPos >2 Then
     GrabarRollaTrack(0,0)
     End If
     Else
     If MaxPos > 2  And ROLLCARGADO  Then
     'aca graba el roll con Roll.trk(1,NA).inst
     GrabarRoll () ' graba roll en edicion, borro todo el undoï¿½?
     ' no el undo dolo se debe borrar al ahcer nuevo creo
     End If
     End If
     
     MenuNew=0
     carga=1
     '/
     
End Sub

Sub CTRL1060 (ByRef SALIDA As INTEGER) ' <========== crea track y reemplaza al existente en la edicion
     'CONDICIONES INICIALES PARA UBICAR EL GRAFICO 30-03-2025
     '----------------------------------------------------
     BordeSupRoll = Int((ALTO ) /18) ' (1400 )/18 integer = 77
     inc_Penta = Int((ALTO - BordeSupRoll) /(40)) ' 26 double 1330/66 para 1400 resolu
     BordeSupRoll = BordeSupRoll -  66* inc_Penta ' de inicio
     '----------------------------------------------
     instruOld=instru
     pmTk(0).patch=CUByte(instru)
     pmTk(ntk).patch=CUByte(instru)
   Print #1,"abrirRoll,  reiniciar "; abrirRoll, reiniciar
FILEFLUSH(-1)
     If abrirRoll=NO_CARGAR Then
          Print #1,"1060 abrirRoll=NO_CARGAR_ROLL entro"
          abrirRoll=CARGAR
          cargacancion=NO_CARGAR_PUEDE_DIBUJAR
          If reiniciar=1 Then
               ThreadDetach(threadloop)
               usarmarcoOld=usarmarco
               reiniciar=1
          End If
          If reiniciar=0 Then
               reiniciar=1
               usarmarcoOld=usarmarco
          End If
          Print #1,"sale de 1060 abrirrol,reiniciar, cargacancion ", abrirRoll, reiniciar, cargacancion
          SALIDA =1
     End If
     
     
End Sub

Sub CTRL1061 (ByRef SALIDA As INTEGER) ' <====== crear pista en cancion con lo elegido
     NuevaCancion=SI
     ntk = CountItemListBox(PISTASROLL)+ 1
     Tope=ntk  '' (*A)
     Print #1,"//creando Pista nueva ",ntk
     If ntk > 32 Then
          Print #1,"exit select ntk> 32"
          SALIDA=1 ''Exit Select
          Exit SUB
     End If
     instru=Tope
     '            print #1,"instru en 1061 , toma el ultimo ",instru
     
     NombrePista=RTrim(Mid(NombreInst(instru), 1,21))
     '            Print #1, "NombrePista en 1061 sin nro track ",NombrePista
     '            print #1,"porque se resetea? pathdir",pathdir
     If CANCIONCARGADA=true Or NombreCancion <> "" Then
          ' armó el nombre de pista nuevo, pero permite modicifar
          
          EntrarNombrePista(NombrePista,hwndC )
     End If
     
     AddListBoxItem(PISTASROLL, "["+STR(ntk) +"]"+NombrePista) 'SOLO EN VENTANA EN DISCO NO HAY UNUMEROS
     
     ' crear pista en disco
     'MaxPos=2
     nombre= NombreCancion+"\"+NombrePista+".rtk"
     Print #1,"nombre en 1061",nombre
     
     Print #1,"CantTicks ",CantTicks
     '''Tope=Tope+1 ' NO HAY NECESIDAD DE INCREMENTAR EN (*A) SE INCREMENTA SOLO
     ''' para cuando las pistas esten juntas en un archivo ->ZGrabarTrack(ntk)
     Tope=ntk
     If ntk=1 Then '''Tope And Tope > 2 Then ' el usuario podria estar dando click a otras pistas ya entradas
          ReDim (Roll.trk ) (1 To CantTicks,NB To NA)
          ReDim (Track(ntk).trk ) (1 To CantTicks,1 To lim3)
     Else
          ReDim (Track(ntk).trk ) (1 To CantTicks,1 To lim3)
     End If
     ' EL TRACK SE CREA AL GrabarRollaTrack y debe tener CantTicks
     NB => 0 + (desde-1) * 13
     NA => 11 + (hasta-1) * 13
     
     titulosTk(ntk)=nombre
     pmTk(ntk).desde=desde
     pmTk(ntk).hasta=hasta
     pmTk(ntk).NB=NB
     pmTk(ntk).NA=NA
     pmTk(ntk).MaxPos=2 '''=POSN
     pmTk(ntk).posn=2
     pmTk(ntk).notaold=0
     pmTk(ntk).Ticks=2
     pmTk(ntk).vol=100
     pmTk(ntk).patch=ntk
     pmTk(ntk).canalsalida=ntk -1
     ' usamos encancion=1 para grabar dentro de la cancion
     posicion=1
     posn=2
     *po = hasta -1
     GrabarTrack(ntk)
     abrirRoll=NO_CARGAR
     If ntk=1 Then
          ''  abrirRoll=CARGAR ' en 383 estaba
          cargacancion=NO_CARGAR_PUEDE_DIBUJAR
          CANCIONCARGADA=TRUE
          NADACARGADO=FALSE
     End If
     ' If ntk>=2 Then ' en 383 estaba
     '   cargacancion=CARGAR_NO_PUEDE_DIBUJAR
     '   abrirRoll=NO_CARGAR
     '   CANCIONCARGADA=FALSE
     '   NADACARGADO=TRUE
     ' EndIf
     
     
End Sub
' --- FALTAN MAS
Sub CTRL1063 ()
     'NOTA INICIAL PEDIR ELEGIR UNA C,D,E,F,G,A,B NADA DE # NI BEMOLES
     ' genera solo una vez bien y solo levantando rollgrafico y luego darle al menu 9.0
     ' generar , si se borra con NUEVO y se desea generar otra cancela todo!
     ' si al levantar Roll se ejecuta NUEVO en grafico y luego GENERAR tmbien
     ' cancela algo esta mal en NUEVO--
     
     menuOldStr ="[GEN]"
     
     COMEDIT=ENTRADA_NOTAS
     EntrarTeclado ()
     
     
End Sub
'''-///////////// FIN  RUTINAS DE VENTANA PRINCIPAL ROLLCONTROL ////////
Sub CTRL1068(hmessages As hmenu)
     
     HabilitarPatrones=GetStateMenu(hmessages,1068)
     Select Case HabilitarPatrones
     Case  3
          HabilitarPatrones=0
          SetStateMenu(hmessages,1068,0)
          SetStateMenu(hmessages,1064,1)
          SetStateMenu(hmessages,1065,1)
          SetStateMenu(hmessages,1066,1)
          ' SetGadgetText(TEXT_TOPE,"        ")
     Case 0
          HabilitarPatrones=3
          SetStateMenu(hmessages,1068,3)
          SetStateMenu(hmessages,1064,0)
          SetStateMenu(hmessages,1065,0)
          SetStateMenu(hmessages,1066,0)
          
          SetGadgetText(TEXT_TOPE,"PATRONES")
     End Select
     
     
End Sub

Sub ctrl1070 (hmessages As hmenu)
     nVerEscalasAuxiliares=GetStateMenu(hmessages,1070)
     Select Case nVerEscalasAuxiliares
     Case  3
          nVerEscalasAuxiliares=0
          SetStateMenu(hmessages,1070,0)
     Case 0
          nVerEscalasAuxiliares=3
          SetStateMenu(hmessages,1070,3)
     End Select
     
     
End Sub

Sub CTRL1071(hmessages As hmenu)
     nVerCifradoAcordes=GetStateMenu(hmessages,1071)
     Select Case nVerCifradoAcordes
     Case  3
          nVerCifradoAcordes=0
          SetStateMenu(hmessages,1071,0)
     Case 0
          nVerCifradoAcordes=3
          SetStateMenu(hmessages,1071,3)
          
     End Select
     
     
End Sub

Sub CTRL1074() '' Parametros de Roll y Track(0) en memoria
     
     'Type dat Field=1
     ' nota As UByte =0 ' 1 a 12, en un futuro contendra nota, octava, canal etc
     ' dur As  UByte =0 ' duracion 1 a 180, tambien tendra rasguidos distintos programables por usuario o fijos
     ' vol As  UByte =0 ' volumen hasta 127 es volumen desde ahi es escala 128 a 255 =127 escalas
     ' pan As  UByte =0 ' paneo + o -
     ' pb  As  UByte =0 ' pitch bend + o -
     ' inst As UByte =0 ' instrumento para cada nota podra ser distinto 1 to 128
     ' ' Nota de escala son 12 ..bemol o sostenido son 2
     ' ' entonces en 14 numero stengo la info
     ' ' 129 -> c,130->c#,131->d...140->B--, 141-sos,142,bemol
     ' ''t   As Ulong   '  ticks por ahroa no
     'End Type
     '' dentro del vol pondremso las escalas
     '' chords http://www.looknohands.com/chordhouse/piano/ ahi hay 168 escalas..!!
     '' en vol tengo desde 129 a 255 para numerar escalas. si faltan puedo usar pan o pb
     '' l aidea es poner en que escala esta cada nota o compas y asi poder tener cambios de escla
     '' y construir los acordes que se quieran construir es esa escala de esea nota o del compas o
     '' la escala del ultimo cambio...por default la escala sera C mayor..
     'Type inst
     ' As dat trk(Any, Any)
     'End Type
     'Dim Shared As inst Roll ' para visualizar y tocar
     ' Type inst
     ' As dat trk(Any, Any)
     'End Type
     
     'Type poli Field=1 ' para guardar la secuencia
     ' dur As  UByte =0   ' duracion
     ' dur2 As UByte =0   ' SONIDO ON/OFF
     ' dur3 As UByte =0   '
     ' dur4 As UByte =0   '
     ' dur5 As UByte =0   '
     ' dur6 As UByte =0   '
     ' dur7 As UByte =0   '
     ' dur8 As UByte =0   '
     '
     ' nota As UByte =0 ' en un futuro contendra nota, octava, canal etc
     ' vol As  UByte =0 ' volumen
     ' pan As  UByte =0 ' paneo
     ' pb  As  UByte =0 ' pitch bend
     ' nnn As UByte =0' se usa para escala canal etc
     ' tick As ubyte =0' 128 tiene la redonda *1,75 segun pesoDur, 1 la cuartifusa o garrapatea todavia no la uso
     ' acorde  As ubyte =0 ' 1 a 12 , son el se hara el sort
     'End Type
     ' posn As Integer =0' de roll todavia no lo uso para generar secuencia
     ' comentarios Para Futuro:
     ' tick y posn seria para tener una relacion entre ticks los 128, y la posicin
     ' de roll, o sea  en que posicion o columna esta la nota en Roll
     ' acorde, no se si seria necesario quiere indicar si hay o no un acorde
     ' una forma de disminuir el algoritmo de lectura posterior....a verlo....
     'Type sec
     ' As poli trk(Any, any)
     'End Type
     
     
     'ReDim Shared Track  (0 To 32) As sec ' tracks para guardar,.. y tocar
     '    Roll.Trk(1,i1).nota ' As UByte =0 ' 1 a 12, en un futuro contendra nota, octava, canal etc
     '    Roll.Trk(1,i1).dur  ' As UByte =0 ' duracion 1 a 180, tambien tendra rasguidos distintos programables por usuario o fijos
     '    Roll.Trk(1,i1).vol  ' As UByte =0 ' volumen hasta 127 es volumen desde ahi es escala 128 a 255 =127 escalas
     '    Roll.Trk(1,i1).pan  ' As UByte =0 ' paneo + o -
     '    Roll.Trk(1,i1).pb   ' As UByte =0 ' pitch bend + o -
     '    Roll.Trk(1,i1).inst ' As UByte =0 ' instrumento para cada nota podra ser distinto 1 to 128
     ' PUERTO DE SALIDA O DISPOSITIVO
     '''===>>   pmTk(0).portout      ' ubyte  a ubyte
     ' CANA LDE SALIDA EN ESE DISPOSITIVO
     '''===>   pmTk(0).canalsalida ' ubyte a ubyte
     
     
     
End Sub

Sub execwin (ByRef Ejercicio As string)
winexec  ("notepad.exe "+ ejercicio,SW_SHOWNORMAL)
 
 '''ShellExecute(NULL, "edit", ejercicio, NULL, NULL, SEE_MASK_NOASYNC)
End Sub

Sub CTRL10884( ByRef cadenapulsos As String)
     
     MESSAGEBOX (hWndC, "ENTRE UNA CADENA 3011310030003 EN UN ARCHIVO NUEVO O EXISTENTE DE CUALQUIER LONGITUD EL 1,2,3 INDICARA SONIDO EL 0 SIN SONIDO","CARGA DE PULSOS 1,2,3,0, fuertes 3, semi fuerte 2, 1 normal, 0 silencio,  ",MB_OK)
     Dim As String Ejercicio= OpenFileRequester("CREAR O CARGAR ARCHIVO CON UNA CADENA LUEGO GRABELA",ROLLDIR,"Texto (*.txt )"+Chr(0)+"*.txt"+Chr(0), OFN_CREATEPROMPT)
     Sleep 500
     Dim As Integer fi = FreeFile
     ''''Dim As String cadenapulsos
     ''If Ejercicio > "" Then
                    
          ''result=shell  ("notepad.exe "+ ejercicio) 'interrumpe la ejecucion espera que termine
          ' espera la entrada del usuario ,,,es inevitable muestre la consola por ahora
      threadwin=THREADCALL execwin (Ejercicio) 
      ThreadWait threadwin 
Print #1,"ARCHIVO ";Ejercicio

ParenthWnd =0
   

 Do  
   ParenthWnd = FindWindow("Notepad",null) 
 ''Print #1,"ParenthWnd  ...";ParenthWnd 
   SetForegroundWindow(ParenthWnd)
   If ParenthWnd = 0 Then
      Exit Do
   EndIf 
   Sleep 1000
 Loop     




     
''06-07-2026 SI ES ARCHIVO NUEVO TAMBIEN FUNCIONA SIN CERRAR EL PROGRAMA     

Do                
     If Open ( ejercicio For Input As FI ) =0 Then
Print #1,"ABRE HABER SI  HAY ALGO  "; ejercicio
          If Lof(FI) > 0 Then ' SI GRABO ALGO
Print #1,"LEE  "; ejercicio
               Input #fi, cadenapulsos
               Close FI
         If  cadenapulsos > "" Then
            Print #1, "2-cadenapulsos "; cadenapulsos
            Exit DO
         EndIf 
      Else
         Close FI
         Sleep 1000  
          End If
  Else
     ''NO PASA NADA
  EndIf
  Sleep 4000
Loop
''    winexec  ("notepad.exe "+ ejercicio,SW_SHOWNORMAL) '' no espera que termine sigue
''Print #1,"result winexec "; result
 ' winexec da 33 como exito en vez de 0 para otra vuelta debo resetear sino no entra
' eliminamos no guardamos el result de win exec
      
     
End Sub

sub CTRL10901 ()
     trabaspace=0
     PARAR_PLAY_MANUAL=SI ' DETIENE EL PLAY VEREMOS
     PARAR_PLAY_EJEC=SI
     Sleep 20
     playloop=NO:playloop2=NO
     play=NO:Cplay=no:playb=No:playEj=NO
     s5=2 ' el loop necesita menos cpu se libera
     trasponer=0
     For i3 As Integer  = 1 To Tope
          portsal=CInt(pmTk(i3).portout)
          alloff(pmTk(i3).canalsalida,portsal)
          allSoundoff( pmTk(i3).canalsalida, portsal )
     Next i3
     Sleep 1
     For i3 As Integer  = 1 To TopeEjec
          portsal=CInt(pmEj(i3).portout)
          alloff(pmEj(i3).canalsalida,portsal)
          allSoundoff( pmEj(i3).canalsalida, portsal )
     Next i3
     Sleep 1
     Parar_De_Dibujar=NO
     If instancia=ARG7_NOMBRECANCION Or instancia= ARG107_FICTICIO Or instancia < ARG3_TITU Then
     Else
          SetGadgetstate(BTN_ROLL_EJECUTAR,BTN_LIBERADO)
          SetGadgetstate(BTN_MIDI_EJECUTAR,BTN_LIBERADO)
     End If
     '-------------------------------------------------------------------------
End Sub


Sub CTRL1092()
     ' cada vez que cambio el patch debo usar esta rutina de nuevo proque tiene el changueprogram
     ' abrir un midi-in ...con callback
     ' tmbien deberia abrir el port out para que suene los que entra por midi-in!
     ' eso se hace en abrir midi out
     ' no depende del numero de pista de ejecucion,sino del portin solamente,,,
     '            abrirMIDIin=1
     'If abrirMIDIin=1 Then ' grabacion desde teclado ...entr mal los valores por ahora
     '   abrirMIDIin=0
     'NTK??? vale cero al comienzo ergo es la ultima  ejecucion de trackas ...32+1 sera de ejec
     '' çççç SEGUIRACA AJUSTE DEPORTOUT....05-05-2022
     ' deberiamos, 1) seleccionar el portIN de la pista ejec y luego abrir ejecutando esta accion
     ' se podra usar mycallback mas de 1 vez en distinto port ? supongo que si,.,,,
     ' SI ya esta abierto el portin no abrirlo por 2da vez...eso requiere controlar la apertura
     ' de los portin tambien JMGJMGJMG QUEDA PARA DESPUES AHORA VEREMOS APERTURA
     ' Y CIERRE EN DISPOSITIVOS....
     '----> seguir aca ÇÇÇÇÇÇ debo
     ' portin y proout se ajustan antes en seleccion midi-in midi-out
     ' y tambien se seleciona antes el instrumento
     ' EL PORTOUT ES SOLO PARA EL TECLADO QUE ESTA TOCANDO EN ESA PISTA
     ' JODE A LA EJECUCION PLAYTOCA ALL??? cbxgrab(i) es de ejecuciones
     ' pero al abrir un portin lo abro para todo el progrma
     ' una cosa es abrir un IN y otra ajustar un IN a una pista
     ' la columna G tiene incidencia en ambas listas la moveremos al centro
     Dim As UByte portin1092, portout1092
     GrabarEjec=0 '' teclado a todo volumen a 127 solo para tocar y oirse sin grabar
     For  i As Short =1 To 32
''siempre tomamo sgrab aunque escuchemos la cancion y querramos tocar en una pista
'' esa pista se identificara con cbxgrab
          If  CheckBox_GetCheck( cbxgrab(i))= 1  Then ''''Or CheckBox_GetCheck( cbxejec(i))= 1 Then
               portin1092  = tocaparam(i).portin ' PREVIAMENTE SELECCIONADO
               portout1092= tocaparam(i).portout ' PREVIAMENTE SELECCIONADO
               ntoca=i
               portsal=portout1092
               instru=CInt(tocaparam(i).patch)
               patchsal=instru
               Print #1,"1) instrumento en abrir midi-in ", instru
               
               'instru, canal, portsal abre ahora distinto para cada pista
               ' el portin y portout podrian ser los mismos pero igual hay que seleccionarlos antes
               ' debo cambiar por toaparam ??? es lo mismo ambos se cargaen el la seleccion
               ' con el mismo valor pmEj(i).xxx=tocaparam(i).xxx
               ChangeProgram ( tocaparam(i).patch  , tocaparam(i).canal, tocaparam(i).portout)
      pmEj(i).vol=90
      tocaparam2(i).vol=90 ' versionEJEC=2
      Globalvol=90
      pmEj(i).pan=64
      tocaparam2(i).pan=64 ' versionEJEC=2
      Globalpan=64

               Exit For  ' termina con el 1er seleccionado solo se toma 1 sola accion
          End If
     Next i
     If ntoca = 0 Or tocaparam(1).nombre="" Then ' abro el 1 por default
          Print #1, "1] case 1092 portin, ntkp  ", portin, ntkp
          selportEjec (1,1) 
          Print #1, "2] case 1200 portin, ntkp  ", portin, ntkp
          
          pmEj(1).portin=CUByte(portin) ' evitamos el cero
          tocaparam(1).portin=pmEj(1).portin
'------------------
        'selportEjec (1,1)
        'CTRL1205  ' abre portout
        portin1092  = tocaparam(1).portin ' PREVIAMENTE SELECCIONADO
        portout1092= tocaparam(1).portout ' PREVIAMENTE SELECCIONADO
        ntoca=1
        portsal=portout1092
        instru=CInt(tocaparam(1).patch)
        patchsal=instru
        Print #1,"2) instrumento en abrir midi-in ", instru
               
               'instru, canal, portsal abre ahora distinto para cada pista
               ' el portin y portout podrian ser los mismos pero igual hay que seleccionarlos antes
               ' debo cambiar por toaparam ??? es lo mismo ambos se cargaen el la seleccion
               ' con el mismo valor pmEj(i).xxx=tocaparam(i).xxx
               ChangeProgram ( tocaparam(1).patch  , tocaparam(1).canal, tocaparam(1).portout)
        pmEj(1).vol=100
        tocaparam2(1).vol=100 ' versionEJEC=2
        Globalvol=100
        pmEj(1).pan=64
        tocaparam2(1).pan=64 ' versionEJEC=2
        Globalpan=64

        
     EndIf
'------------------------
     Print #1,"listinAbierto( portin1092) ",listinAbierto( portin1092)
     Print #1,"listInCreado(portin1092) ",listInCreado(portin1092)
     If  listinAbierto( portin1092) = 0 Then
          If listInCreado(portin1092)  = 0 Then
               midiin(portin1092) = rtmidi_in_create_default()
               listInCreado(portin1092)  =1
          End If
          Print #1,"AAAA ..abriendo portin y call back",*nombrein( portin1092 )
          '' messageCallback(3)=127
          open_port (midiin(portin1092 ), portin1092, *nombrein( portin1092 ) )
          set_callback midiin(portin1092 ), @mycallback, pmsgCallBack
          ' por ahrao iognoramos otros tipsod de mensaje
          ''              rtmidi_in_ignore_types  (midiin(portin1092 ), 1, 2, 4)
          teclado=1
          listinAbierto( portin1092) = 1
          jgrb=0 '''<<< ESTO CAUSABA EL BORRADO Y TUVE  QUE PONER EL REDIM DE CARGAIN PERO ESTA MEJOR
          
     End If
     HabilitarMIDIIN=1 ' tengo seleccionado portin
     
End Sub
'---------------------------------------------------------------
Sub  SilenciosAntesDeTocar ( )
Print #1,"ENTRA SILENCIOS  "
kSilencio=1 
Dim  As Double Tie1=0
     Tie1=Timer
      Do While (startcall=0)  
         kSilencio=kSilencio+1  ' son ticks y son relativos al TiempoPatron  
        duracion (Tie1 ,TickPlay) ' si es cero no 1 no hay duracion es acorde
        Tie1 =Tie1 +TickPlay
''EN DELTA PONDRE LA CANTIDAD DE TICKS NO EL TIEMPO!! ESO NO SERIA DEPENDIENTE DEL TIEMPOPATRON        
      Loop
 
End Sub
'------------------------------------------
Function WindowState(hwnd As hwnd) As integer
     Dim wp As   WINDOWPLACEMENT
     wp.length = sizeof(WINDOWPLACEMENT) '' IMPORTANTE: Inicializar longitud
     '' Obtener la ubicación y estado
     If (GetWindowPlacement(hwnd, @wp)) Then
          ''// Verificar si showCmd indica maximizado
          Return wp.showCmd
          '        if (wp.showCmd = SW_SHOWMAXIMIZED) Then
          '            Print #1, "wp.showCmd max ",wp.showCmd
          '            return TRUE
          '        EndIf
          
     End If
     
End function

Sub MIA ()
     If MOV_FLAG=1 And mov8 > 0 Then
          SetTrackBarPos(5,Int(MovieGetCurrentPosition(mov8)/1000000))
     End If
     
End Sub
Sub playmedio()
     Playmovie(mov8)
     
End Sub

Sub CTRL1094(titulo As ZString ptr) 'CAMBIAMOS CON EL VIEJO QUE ANDA LA PAUSA
     Dim  As String ENTRADA, MEDIADIR
     Print #1, "*titulo en ctrl1094 ", *titulo
     ENTRADA=*titulo
     Dim As Integer xh=InStrRev ( ENTRADA,"\")
     MEDIADIR=MID(ENTRADA,1,xh)
     SetWindowText(hwndC, ENTRADA)
     Print #1,"entrada recibida en 1094 "; ENTRADA
     mov8=0
     tic=1
     ' agregamos loop
     ' SE AGREGO CONTROL VISUAL DE VELOCIDAD Y ADELANTO Y RETROCESO CON FLECHAS ADEMAS DE CLICK DE MOUSE
     ' QUE TIENE POR DEFECTO
     ' ESTA RUTINA FUNCIONA MEJOR EN RESOLUCION X 168O  O 1920
     ' SICRONIZACION LA IDEA ES AHORA TENGO UNA WAV O MP3 QUE LO EJECUTO
     ' LUEGO EL USUARIO TOCA ALGO PARA ACOMPAÑAR AL AUDIO... Y LO GRABA
     ' TENGO UN AUDIO Y UNA GRABACION, O DISPARO EL AUDIO AL DIPARAR LA EJECUCION GRABADA
     ' O DISPARO LA EJECUCION AL DAR EJECUTAR AL AUDIO. PRIMERO HAREMOS QUE LA EJECUCION
     ' GRABADA DISPARE AL AUDIO YA CARGADO. O PODRIAMOS CARGAR EL AUDIO AL EJECUTAR LA
     ' PISTA DE EJECUCION GRABADA COMO DATO EL PATH DE LAUDIO Y SU NOMBRE LO PASAMOS COMO
     ' ARGUMENTO AL REPRODUCTOR (ENTRADA) ESTE EMPIEZA A EJECUTAR Y TAMBIEN LA PISTA DE EJECUCION.
     '---------- LA IDEA ESTA BUENA PERO LABURARLO SERA LA CUESTION...
     ' 1) CONSTRUIR QUE UNA ACCTION DAR PLAY A UNA EJECUCION MANDE A EJECUTAR UN WAV O MP3
     Dim As Integer largo, orig,ticks,altov, REPE=0
     Dim As float velocidad=1.0
     Dim As String vels=Str(velocidad),B="@",M="M NO",VelAudio="000"
     Dim As BOOLEAN CICLO=FALSE
     Dim As HWND quehwnd
     largo=ANCHO*3/4
     orig=largo
     ticks=100
     ''  WS_OVERLAPPED | WS_SYSMENU | WS_CAPTION | WS_MINIMIZEBOX
     Dim As Integer ANCHOWIN, PANTALLAX=GetSystemMetrics(SM_CXSCREEN),volume
     ''Print #1, "ANCHO PANTALLA ", PANTALLAX
     ''Print #1, "ENTRADA ", ENTRADA
     Dim As Integer HABILITA6=0
     Select Case PANTALLAX
     Case 1680
          ANCHOWIN=ANCHO*6/7
     Case 1920
          ANCHOWIN=ANCHO*6/8
     Case Else
          ANCHOWIN=ANCHO*6/7
     End Select
     Dim As Integer oldX, oldy
     oldY=ALTO*4/6
     hwndMEDIA=OpenWindow("MP3, WAV, MID, M4A",oldX,oldY,ANCHOWIN,ALTO/6, WS_OVERLAPPED Or WS_SYSMENU  Or WS_MINIMIZEBOX Or WS_VISIBLE  , WS_EX_TOPMOST)
     'ESTA ES SIZABLE'hwndMEDIA=OpenWindow("AUDIO MP3, WAV",0,ALTO*5/6,ANCHO,ALTO/6,WS_OVERLAPPEDWINDOW Or WS_VISIBLE, WS_EX_TOPMOST)
     altov=sizey*4/6
     
     ButtonGadget(1,10,altov,20,20,"X"):GadgetToolTip(1,"PARAR")
     ButtonGadget(2,40,altov,20,20,"|>"):GadgetToolTip(2,"EJECUTAR")
     ButtonGadget(3,70,altov,20,20,"||"):GadgetToolTip(3,"PAUSA")
     ButtonGadget(6,100,altov,20,20,"<<"):GadgetToolTip(6,"Disminuye velocidad")
     ButtonGadget(7,130,altov,20,20,">>"):GadgetToolTip(7,"Incrementa velocidad")
     ButtonGadget(8,160,altov,20,20,"+"):GadgetToolTip(8,"Abre wav mp3 o mid, en resolucion horizontal 1680 o 1920 se ve mejor la escala")
     textgadget(9,200,altov,60,20,"1.0"):GadgetToolTip(9,"VELOCIDAD DE EJECUCION")
     ButtonGadget(10,300,altov,40,20,B):GadgetToolTip(10,"CICLO REPETITIVO")
     ButtonGadget(11,360,altov,40,20,M):GadgetToolTip(11,"METRONOMO SI/NO")
     ButtonGadget(12,420,altov,40,20,"+VeM"):GadgetToolTip(12,"+VELOCIDAD METRONOMO")
     ButtonGadget(13,460,altov,40,20,"-VeM"):GadgetToolTip(13,"-VELOCIDAD METRONOMO")
     
     ButtonGadget(14,540,altov,40,20,"+VoI"):GadgetToolTip(14,"+VOLUMEN IZQ METRONOMO")
     ButtonGadget(15,580,altov,40,20,"-VoI"):GadgetToolTip(15,"-VOLUMEN IZQ METRONOMO")
     ButtonGadget(16,640,altov,40,20,"+VoD"):GadgetToolTip(16,"+VOLUMEN DER METRONOMO")
     ButtonGadget(17,680,altov,40,20,"-VoD"):GadgetToolTip(17,"-VOLUMEN DER METRONOMO")
     
     ButtonGadget(18,740,altov,80,20,"+VolAudio"):GadgetToolTip(18,"+VOLUMEN AUDIO")
     textgadget  (TEXT_VOLUMEN_AUDIO,830,altov,40,20, VelAudio):GadgetToolTip(TEXT_VOLUMEN_AUDIO,"VOLUMEN DE AUDIO")
     ButtonGadget(19,880,altov,80,20,"-VolAudio"):GadgetToolTip(19,"-VOLUMEN AUDIO")
     ButtonGadget(20,970,altov,80,20,"+Retraso"):GadgetToolTip(20,"+RETRASO METRONOMO")
     ButtonGadget(21,1050,altov,80,20,"-Retraso"):GadgetToolTip(21,"-RETRASO METRONOMO")
     
     
     hwndTG=TrackBarGadget(5,5,sizey*1/6,sizex-20,30,0, ticks, TBS_NOTICKS  )
     GadgetToolTip(5,"Pausar una sola vez y Avanzar o Retroceder con Flechas Der/Izq or Dragar el Mouse Sobre La Cinta")
     
     WindowStartDraw(hwndMEDIA)
     fillrectdraw(12,sizey*3/6,&hffffff)
     
     Dim As Integer med=(largo-20)/20, i1,i2,i3 'cantidad de letras si el tamaño del font es 10
     Dim regla As String
     Dim As String parte, num
     parte = "_|"
     Dim As Integer LIMPIA=1
     
     For i1 = 1 To 100
          i2=Len(Str(i1))
          If i2=1 Then
               num="0"+ Str(i1)
          Else
               num= Str(i1)
          End If
          If  i1 Mod 5 = 0 Then
               
               regla=regla+ num
          Else
               regla=regla + parte
          End If
     Next i1
     TextDraw(12,sizey*3/6,regla,&hffffff)
     StopDraw
     
     SetTimer(hwndMEDIA,1,10,Cast(TIMERPROC,@MIA()))
     Dim wmParam As WPARAM
     If ENTRADA > "" Then
          Print #1,"////ENTRADA ",ENTRADA
          fileflush(-1)
          mov8=loadmovie(GadgetID(4),ENTRADA,0,0,WindowWidth(hwndMedia)-30,WindowHeight(hwndMedia)-110)
          SetTrackBarMaxPos(5,Int(GetEndPosMovie(mov8)/1000000 ))
          threadmovie = threadCall playmedio()
          SetRateMovie(mov8,1)
          MOV_FLAG=1
          LIMPIA=1
          ENTRADA=""
     End If
     Dim posicion As FLOAT
     Dim r As RECT ' Variable to receive window rectangle
     Dim retval As Long ' Variable for return value
     retval = GetWindowRect(hWndmedia, @r)
     oldX=r.Left
     oldY=r.Top
     retrasoMetronomo=retrasoMetronomoRoll
     Dim As UByte usoflechas=0
     Do
          oldY=ALTO*4/6
          event=WaitEvent()
          quehwnd=GetForegroundWindow
          If quehwnd = hwndMEDIA Then
               If  usoflechas=1 Then
                    threadmovie = threadCall playmedio()
                    usoflechas=0
               End If
               
               If GetAsyncKeyState(VK_RIGHT) Then ' CON MULTIJEY ANDA MAL USARE GetAsyncKeyState EN OTROS LADOS
                    If mov8 > 0 Then
                         MOV_FLAG=1
                         Pausemovie(mov8)
                         MovieSetPositions(mov8,cast(double,getTrackBarPos(5)+2)*1000000+10,GetEndPosMovie(mov8) )
                         usoflechas=1
                         ' threadmovie = threadCall playmedio()
                    End If
               End If
               If GetAsyncKeyState(VK_LEFT) Then
                    If mov8 > 0 Then
                         MOV_FLAG=1
                         Pausemovie(mov8)
                         MovieSetPositions(mov8,cast(double,getTrackBarPos(5)-2)*1000000-10,GetEndPosMovie(mov8) )
                         usoflechas=1
                         ' threadmovie = threadCall playmedio()
                    End If
               End If
               If GetAsyncKeyState(VK_SPACE) Then
                  While InKey <> "": Wend
                   
                  LIMPIA=1
                  If mov8 > 0  Then 
                    If  MOV_FLAG=1 Then
                        Pausemovie(mov8)
                        MOV_FLAG=3 'sin sonido de metronomo el loop del metronomo sigue
                        Sleep 500
                    ElseIf  MOV_FLAG=3 Then
                        oldY=ALTO*4/6
                        threadmovie = threadCall playmedio()
                        MOV_FLAG=1
                        Sleep 500
                    End If
                  End If
               EndIf  
               If Event=EventClose Or MOV_FLAG=99 Then
                    If mov8 > 0 Then
                         FreeMovie(mov8)
                    End If
                    mov8=0
                    MOV_FLAG=0
                    tic=0
                    terminar_metronomo=1
                    medio_metronomo_on=FALSE
                    close_window(hwndMEDIA)
                    Sleep 5
                    Exit Do
               End If
          End If
          If event=EventGadget Then
               Select case EventNumber
               Case 1   'STOP  empieza desde el principio de nuevo
                    LIMPIA=1
                    B="@"
                    CICLO=FALSE
                    If mov8 > 0 Then
                         stopmovie(mov8)
                         MOV_FLAG=3 'sin sonido de metronomo el loop del metronomo sigue
                    End If
                    
               Case 2  ' PLAY
                    LIMPIA=1
                    Sleep 5
                    If mov8 > 0 Then
                         oldY=ALTO*4/6
                         threadmovie = threadCall playmedio()
                         MOV_FLAG=1
                    End If
               Case 3  ' PAUSE
                    LIMPIA=1
                    If mov8 > 0 Then
                         Pausemovie(mov8)
                         MOV_FLAG=3 'sin sonido de metronomo el loop del metronomo sigue
                    End If
               Case 5 ' TRACKBAR
                    LIMPIA=1
                    If GetAsyncKeyState(1)< 0 Then
                         If mov8 > 0 Then
                              MovieSetPositions(mov8,cast(double,getTrackBarPos(5))*1000000,GetEndPosMovie(mov8) )
                         End If
                    End If
               Case 6 '' play speed menor
                    If mov8 > 0 Then SetRateMovie(mov8,GetRateMovie(mov8)-0.01) EndIf
                    velocidad=velocidad-0.01
                    vels = Str(velocidad)
                    SetGadgetText(9,vels)
                    HABILITA6=0
               Case 7  '' play speed mayor
                    If mov8 > 0 Then SetRateMovie(mov8,GetRateMovie(mov8)+0.01) EndIf
                    velocidad=velocidad+0.01
                    vels = Str(velocidad)
                    SetGadgetText(9,vels)
                    'HABILITAMOS 6 NO SE PORQUE MIERDA SE DESHABILITA
                    If HABILITA6=0 Then
                         ButtonGadget(6,100,altov,20,20,"<<"):GadgetToolTip(6,"Disminuye velocidad")
                         HABILITA6=1
                    End If
               Case 8
                    #Ifdef UNICODE
                         '' Var OFR = OpenFileRequester("","C:\","Media files (*.avi, *.mp3, *.wmv, *.wav, *.mp4, *.mp2, *.mp1)|*.avi; *.mp3; *.wmv; *.wav; *.mp4; *.mp2; *.mp1|")
                         Var OFR = OpenFileRequester("",MEDIADIR,"Media files (*.mp3, *.wav, *.mid,*.m4a)|*.mp3; *.wav; *.mid,*.m4a|")
                    #Else
                         '' Var OFR = OpenFileRequester("","C:\","Media files (*.avi, *.mp3, *.wmv, *.wav, *.mp4, *.mp2, *.mp1)"+Chr(0)+"*.avi; *.mp3; *.wmv; *.wav; *.mp4; *.mp2; *.mp1"+Chr(0))
                         Var OFR = OpenFileRequester("",MEDIADIR,"Media files (*.mp3, *.wav, *.mid,*.m4a)"+Chr(0)+"*.mp3; *.wav; *.mid;*.m4a"+Chr(0))
                    #EndIf
                   ENTRADA = OFR
                  SetWindowText(hwndC, ENTRADA)
                    '' close_window(hwndMEDIA)  aca no ahce falta poner todo de vuelta!
                    '' hwndMEDIA=OpenWindow(OFR,0,ALTO*5/6,ANCHOWIN,ALTO/6, WS_OVERLAPPED Or WS_SYSMENU  Or WS_MINIMIZEBOX Or WS_VISIBLE  , WS_EX_TOPMOST)
                    ButtonGadget(1,10,altov,20,20,"X"):GadgetToolTip(1,"PARAR")
                    ButtonGadget(2,40,altov,20,20,"|>"):GadgetToolTip(2,"EJECUTAR")
                    ButtonGadget(3,70,altov,20,20,"||"):GadgetToolTip(3,"PAUSA")
                    ButtonGadget(6,100,altov,20,20,"<<"):GadgetToolTip(6,"Disminuye velocidad")
                    ButtonGadget(7,130,altov,20,20,">>"):GadgetToolTip(7,"Incrementa velocidad")
                    ButtonGadget(8,160,altov,20,20,"+"):GadgetToolTip(8,"Abre wav mp3 o mid, en resolucion horizontal 1680 o 1920 se ve mejor la escala")
                    textgadget  (9,200,altov,60,20,Vels):GadgetToolTip(9,"VELOCIDAD DE EJECUCION")
                    ButtonGadget(10,300,altov,40,20,B):GadgetToolTip(10,"CICLO  REPETITIVO")
                    ButtonGadget(11,360,altov,40,20,M):GadgetToolTip(11,"METRONOMO SI/NO")
                    ButtonGadget(12,420,altov,40,20,"+VM"):GadgetToolTip(12,"+VELOCIDAD METRONOMO")
                    ButtonGadget(13,460,altov,40,20,"-VM"):GadgetToolTip(13,"-VELOCIDAD METRONOMO")
                    
                    ButtonGadget(14,540,altov,40,20,"+VoI"):GadgetToolTip(14,"+VOLUMEN IZQ METRONOMO")
                    ButtonGadget(15,580,altov,40,20,"-VoI"):GadgetToolTip(15,"-VOLUMEN IZQ METRONOMO")
                    ButtonGadget(16,640,altov,40,20,"+VoD"):GadgetToolTip(16,"+VOLUMEN DER METRONOMO")
                    ButtonGadget(17,680,altov,40,20,"-VoD"):GadgetToolTip(17,"-VOLUMEN DER METRONOMO")
                    ButtonGadget(18,740,altov,80,20,"+VolAudio"):GadgetToolTip(18,"+VOLUMEN AUDIO")
                    textgadget  (TEXT_VOLUMEN_AUDIO,830,altov,40,20, VelAudio):GadgetToolTip(TEXT_VOLUMEN_AUDIO,"VOLUMEN DE AUDIO")
                    ButtonGadget(19,880,altov,80,20,"-VolAudio"):GadgetToolTip(19,"-VOLUMEN AUDIO")
                    ButtonGadget(20,970,altov,80,20,"+Retraso"):GadgetToolTip(20,"+RETRASO METRONOMO")
                    ButtonGadget(21,1050,altov,80,20,"-Retraso"):GadgetToolTip(21,"-RETRASO METRONOMO")
                    
                    
                    
                    hwndTG=TrackBarGadget(5,5,sizey*1/6,sizex-20,30,0, ticks, TBS_NOTICKS  )
                    GadgetToolTip(5,"Avance Retroceso con Flechas Der/Izq or Click Mouse Sobre La Cinta")
                    WindowStartDraw(hwndMEDIA)
                    fillrectdraw(12,sizey*3/6,&hffffff)
                    
                    For i1 = 1 To 100
                         i2=Len(Str(i1))
                         If i2=1 Then
                              num="0"+ Str(i1)
                         Else
                              num= Str(i1)
                         End If
                         If  i1 Mod 5 = 0 Then
                              
                              regla=regla+ num
                         Else
                              regla=regla + parte
                         End If
                    Next i1
                    TextDraw(12,sizey*3/6,regla,&hffffff)
                    StopDraw
                    SetTimer(hwndMEDIA,1,10,Cast(TIMERPROC,@MIA()))
                    '' Print #1,"FORMATO DE OFR VEMOS ", OFR ''C:\mios\amrm.mp3 VIENE COMPLETO PATH Y NOMBRE
                    
                    If OFR<>""  Then
                         If mov8 > 0 Then
                              FreeMovie(mov8)
                         End If
                         'falta una funcion que haga que todo el archivo se despliege en la longitud
                         ' del track
                         mov8=loadmovie(GadgetID(4),OFR,0,0,WindowWidth(hwndMedia)-30,WindowHeight(hwndMedia)-110)
                         '''' mov8=loadmovie(GadgetID(4),OFR,0,0,sizex,sizey-110)
                         ''SetTrackBarMaxPos(5,Int(GetEndPosMovie(mov8)/1000000 ))
                         SetTrackBarMaxPos(5,Int(GetEndPosMovie(mov8)/1000000 ))
                         ''Print #1,"GetEndPosMovie(mov8) ",GetEndPosMovie(mov8)
                         threadmovie = threadCall playmedio() :SetRateMovie(mov8,1)
                         MOV_FLAG=1 ' con sonido de metronomo el loop del metronomo sigue
                         LIMPIA=1
                         If medio_metronomo_on=TRUE Then
                              Print #1,"LLAMA A METRONOMO EN REPRODUCTOR MEDIOS "
                              terminar_metronomo=0
                              retrasoMetronomo=retrasoMetronomoMedio
                              disparo=1
                              threadmetronomo = ThreadCall metronomo()
                         End If
                         
                         
                         If InStr(UCase (OFR),".MID") > 0 Then
                              Print #1,"OFR ",OFR
                         Else
                              Volume=MovieAudioGetVolume(mov8)
                              Print #1,"Volume en carga ",Volume
                              VelAudio= str((Volume+5000)/50 )
                              If Volume < -5000 Or Volume >0 Then 'if it is less than -10000 or more than 0 there will be an error!
                                   Volume=Volume-50
                                   VelAudio= str((Volume+5000)/50 )
                                   MovieAudioSetVolume(Movie,Volume)
                              End If
                              SetGadgetText(TEXT_VOLUMEN_AUDIO, VelAudio)
                              Sleep(200)
                         End If
                    End If
                    '------------
               Case 10 ''PODRIA USAR  SND_LOOP | SND_ASYNC
                    CICLO=SWITCH (CICLO)
                    Print #1,"CICLO V O F ? "; CICLO
                    If CICLO=TRUE Then
                         B="<->"
                         ButtonGadget(10,300,altov,40,20,"<->"):GadgetToolTip(3,"CICLO REPETITIVO")
                    Else
                         B="@"
                         ButtonGadget(10,300,altov,40,20,"@"):GadgetToolTip(3,"CICLO REPETITIVO")
                    End If
               Case 11  ' sincronia con metronomo
                    medio_metronomo_on=SWITCH(medio_metronomo_on)
                    CPCS=0: CPSS=0
                    If medio_metronomo_on=TRUE Then
                         M="M SI"
                         MOV_FLAG=1 'CON SONIDO
                           'EVITA FUNCIONES METRONOMO EXTERIOR M
                         ButtonGadget(11,360,altov,40,20,"M SI"):GadgetToolTip(11,"METRONOMO SI/NO")
                         Print #1,"LLAMA A METRONOMO  "
                         terminar_metronomo=2 ' para que no entre por cadenaplus ni trackas cargado alguno
                         retrasoMetronomo=retrasoMetronomoMedio
                         threadmetronomo = ThreadCall metronomo()
                                tic=1
                    Else
                         M="M NO"
                         terminar_metronomo=1 ''TERMINA EL LOOP DEL METRONOMO
                         MOV_FLAG=3 'Y SIN SONIDO
                         tic=0
                         ButtonGadget(11,360,altov,40,20,"M NO"):GadgetToolTip(11,"METRONOMO SI/NO")
                         WindowStartDraw(hwndC,410,770,25,25,1) 
                         ImageDraw(Load_image(ROLLDIR+"recur\fondometronomo.bmp"),0,0)
                         StopDraw
                    End If
               Case 12
                    tiempoPatron=tiempoPatron+1
                    SetGadgetText (TEXT_GADGET,Str(tiempoPatron))
               Case 13
                    tiempoPatron=tiempoPatron-1
                    SetGadgetText (TEXT_GADGET,Str(tiempoPatron))
               Case 14
                    velMetronomoIzq=velMetronomoIzq+5
                    If velMetronomoIzq > 100 Then
                         velMetronomoIzq=100
                    End If
                    VolIzq100=Str(velMetronomoIzq)
                    SetGadgetText(TEXT_METRO_VOL_IZQ, "VolM Izq "+ VolIzq100)
                    volhizq =  velMetronomoIzq*65535/100
                    volumenTotal = (CULng(volhDer) Shl 16) Or volhIzq
                    
               Case 15
                    velMetronomoIzq=velMetronomoIzq-5
                    If velMetronomoIzq < 0 Then
                         velMetronomoIzq=0
                    End If
                    ''VolIzq=convA5cifras(velMetronomoIzq)
                    VolIzq100=Str(velMetronomoIzq)
                    SetGadgetText(TEXT_METRO_VOL_IZQ,"VolM Izq "+ VolIzq100)
                    volhizq =  velMetronomoIzq*65535/100
                    volumenTotal = (CULng(volhDer) Shl 16) Or volhIzq
                    
               Case 16
                    velMetronomoDer=velMetronomoDer+5
                    If velMetronomoDer > 100 Then
                         velMetronomoDer=100
                    End If
                    VolDer100=Str(velMetronomoDer)
                    SetGadgetText(TEXT_METRO_VOL_DER,"VolM Der "+ VolDer100)
                    volhder =  velMetronomoDer*65535/100
                    volumenTotal = (CULng(volhDer) Shl 16) Or volhIzq
                    
               Case 17
                    velMetronomoDer=velMetronomoDer-5
                    If velMetronomoDer < 0 Then ' si se baja menos de 10 se conmutan los volumenes y se pone fuerte este y el otro despacio glup bueno queda asi me cansó
                         velMetronomoDer=0
                    End If
                    VolDer100=Str(velMetronomoDer)
                    SetGadgetText(TEXT_METRO_VOL_DER,"VolM Der "+ VolDer100)
                    volhder =  velMetronomoDer*65535/100
                    volumenTotal = (CULng(volhDer) Shl 16) Or volhIzq
                    
               Case 18 ' SUBE VOLUMEN
                    If mov8 > 0 Then
                         Volume=MovieAudioGetVolume(mov8)
                         Volume=Volume+50
                         If Volume >0 Then 'if it is less than -10000 or more than 0 there will be an error!
                              Volume=Volume-50
                         End If
                         Print #1,"case 18 volume + ",Volume
                         MovieAudioSetVolume(Mov8,Volume)
                         
                         VelAudio= str((Volume+5000)/50 )
                         Sleep(200)
                         SetGadgetText(TEXT_VOLUMEN_AUDIO, VelAudio)
                    End If
               Case 19 ' BAJA EL VOLUMEN
                    If mov8 > 0 Then
                         Volume=MovieAudioGetVolume(mov8)
                         Volume=Volume-50
                         If Volume < -5000  Then 'if it is less than -10000 or more than 0 there will be an error!
                              Volume=Volume+50
                         End If
                         ''Print #1,"case 20 volume - ",Volume
                         MovieAudioSetVolume(Mov8,Volume)
                         VelAudio= str((Volume+5000)/50 )
                         Sleep(200)
                         SetGadgetText(TEXT_VOLUMEN_AUDIO, VelAudio)
                    End If
               Case 20
                    retrasoMetronomoRoll=retrasoMetronomoRoll+1
                    retrasoMetronomo=retrasoMetronomoRoll
                    SetGadgetText(TEXT_METRONOMO_RETARDO,"Retraso M "+Str(retrasoMetronomo))
               Case 21
                    retrasoMetronomoRoll=retrasoMetronomoRoll-1
                    retrasoMetronomo=retrasoMetronomoRoll
                    SetGadgetText(TEXT_METRONOMO_RETARDO,"Retraso M "+Str(retrasoMetronomo))
                    
               End Select
          End If
          If WindowState(hWndMEDIA)=SW_SHOWMINIMIZED Then 'SW_SHOWMINIMIZED = 2
               limpia=2
          End If
          If WindowState(hwndMEDIA)=SW_SHOWNORMAL  And limpia=2 Then ' SW_SHOWNORMAL =1
               limpia=0
          End If
          
          '
          retval = GetWindowRect(hWndmedia, @r) ' Get the rectangle for Form1
          If oldY<>r.Top Or oldX<>r.Left Then
               oldX=r.Left
               oldY=r.Top
               If medio_metronomo_on=TRUE Then
                    '   M="M SI"
                    '   MOV_FLAG=1 'CON SONIDO
                    '   ButtonGadget(11,360,altov,40,20,"M SI"):GadgetToolTip(11,"METRONOMO SI/NO")
                    '    Print #1,"LLAMA A METRONOMO por mover ventana "
                    '   terminar_metronomo=0
                    '   retrasoMetronomo=retrasoMetronomoMedio
                    '   threadmetronomo = ThreadCall metronomo()
               End If
          End If
          
          
          '' SE PUEDE RECUPERAR LOS CONTROLES AL MNIMIZAR Y MAZIMIZAR DANDO CLICK EN LAPARTE INFERIOR DE LA VENTANA
          If WM_ENTERSIZEMOVE And LIMPIA=0 Then ''' o WN_MOVE O WM_MOVING INGUNO OBEDECE BIEN DEL TODO
               LIMPIA=1
               ButtonGadget(1,10,altov,20,20,"X"):GadgetToolTip(1,"PARAR")
               ButtonGadget(2,40,altov,20,20,"|>"):GadgetToolTip(2,"EJECUTAR")
               ButtonGadget(3,70,altov,20,20,"||"):GadgetToolTip(3,"PAUSA")
               ButtonGadget(6,100,altov,20,20,"<<"):GadgetToolTip(6,"Disminuye velocidad")
               ButtonGadget(7,130,altov,20,20,">>"):GadgetToolTip(7,"Incrementa velocidad")
               ButtonGadget(8,160,altov,20,20,"+"):GadgetToolTip(8,"Abre wav mp3 o mid, en resolucion horizontal 1680 o 1920 se ve mejor la escala")
               textgadget(9,200,altov,60,20,Vels):GadgetToolTip(9,"VELOCIDAD DE EJECUCION")
               ButtonGadget(10,300,altov,40,20,B):GadgetToolTip(10,"CICLO REPETITIVO")
               ButtonGadget(11,360,altov,40,20,M):GadgetToolTip(11,"METRONOMO SI/NO")
               ButtonGadget(12,420,altov,40,20,"+VM"):GadgetToolTip(12,"+VELOCIDAD METRONOMO")
               ButtonGadget(13,460,altov,40,20,"-VM"):GadgetToolTip(13,"-VELOCIDAD METRONOMO")
               ButtonGadget(14,540,altov,40,20,"+VoI"):GadgetToolTip(14,"+VOLUMEN IZQ METRONOMO")
               ButtonGadget(15,580,altov,40,20,"-VoI"):GadgetToolTip(15,"-VOLUMEN IZQ METRONOMO")
               ButtonGadget(16,640,altov,40,20,"+VoD"):GadgetToolTip(16,"+VOLUMEN DER METRONOMO")
               ButtonGadget(17,680,altov,40,20,"-VoD"):GadgetToolTip(17,"-VOLUMEN DER METRONOMO")
               ButtonGadget(18,740,altov,80,20,"+VolAudio"):GadgetToolTip(18,"+VOLUMEN AUDIO")
               textgadget  (TEXT_VOLUMEN_AUDIO,830,altov,40,20, VelAudio):GadgetToolTip(TEXT_VOLUMEN_AUDIO,"VOLUMEN DE AUDIO")
               ButtonGadget(19,880,altov,80,20,"-VolAudio"):GadgetToolTip(19,"-VOLUMEN AUDIO")
               ButtonGadget(20,970,altov,80,20,"+Retraso"):GadgetToolTip(20,"+RETRASO METRONOMO")
               ButtonGadget(21,1050,altov,80,20,"-Retraso"):GadgetToolTip(21,"-RETRASO METRONOMO")
               
               GadgetToolTip(5,"Avance Retroceso con Flechas Der/Izq or Click Mouse Sobre La Cinta")
               WindowStartDraw(hwndMEDIA)
               fillrectdraw(12,sizey*3/6,&hffffff)
               TextDraw(12,sizey*3/6,regla,&hffffff)
               StopDraw
               MOV_FLAG=1
          End If
          If mov8 > 0 Then
               If GetEndPosMovie(Mov8)=MovieGetCurrentPosition(Mov8) Then
                    Print #1,"LLEGO AL FINAL Y AHORA QUE MIERDA HACE "
                    If CICLO=TRUE Then
                         Print #1,"LLEGO AL FINAL ENTRO POR CICLO TRUE "
                         LIMPIA=1
                         ButtonGadget(10,300,altov,40,20,"<->"):GadgetToolTip(3,"CICLO REPETITIVO")
                         stopmovie(mov8)
                         threadmovie = threadCall playmedio()''':SetRateMovie(mov8,1)
                         MOV_FLAG=1 ' SUENA EL METRONOMO PERO SIGUE EL LOOP del metronomo
                    Else
                         Print #1,"LLEGO AL FINAL ENTRO POR CICLO FALSE "
                         LIMPIA=1
                         ButtonGadget(10,300,altov,40,20,"@"):GadgetToolTip(3,"CICLO REPETITIVO")
                         stopmovie(mov8)
                         MOV_FLAG=3  'DEJA DE SONAR EL METRONOMO PERO SIGUE EL LOOP del metronomo
                    End If
               End If
          End If
          Sleep 15
     Loop
     
     
     
End Sub

Sub CTRL1111() '<========== cambiode escala MUSICAL
     If pasozona1 > 0 Then ' gurdamos en la posicion actual los valores cambiode escala
          selTipoEscala (tipoescala_num)
          selNotaEscala (notaescala_num)
          cambioescala=1
          indEscala=indEscala+1
          
          guiaEscala(indEscala).tipoescala=tipoescala_num
          guiaEscala(indEscala).notaescala=notaescala_num
          If alteracion="sos" Then
               guiaEscala(indEscala).alteracion=3
          End If
          If alteracion="bem" Then
               guiaEscala(indEscala).alteracion=2
          End If
          Print #1,"1111 TIPOESCALA NOTAESCALA ",tipoescala_num, notaescala_num
     End If
     
     
End Sub

Sub CTRL1112() '<========= cambiode a escala MUSICAL Alternativa de la Principal
     
     If pasozona1 > 0 Then ' gurdamos en la posicion actual los valores cambiode escala
          Dim As String notastr
          'tipoescala_num,notaescala_num se pisan de modo q no hace falta inicializar
          EscalaAlternativa (tipoescala_num,notaescala_num)
          cambioescala=1
          indEscala=indEscala+1
          
          guiaEscala(indEscala).tipoescala=tipoescala_num
          guiaEscala(indEscala).notaescala=notaescala_num
          If alteracion="sos" Then
               guiaEscala(indEscala).alteracion=3
          End If
          If alteracion="bem" Then
               guiaEscala(indEscala).alteracion=2
          End If
          Print #1,"1112 Alternativa TIPOESCALA NOTAESCALA ",tipoescala_num, notaescala_num
     End If
     ' podriamos hacer que si seusa una escala los sostenidos se inserten automaticamente  o sea
     ' si llemos de un pentagrama en una escal de E tenemois F#,C#,G#,D#
     ' y cuando pulsamos F,C,G,D el programa podria ajustarlos a sostenidos automaticamente
     ' conviene o no ??? 13-05-2026 pero no la escala dibujada arrib le indica al usuario
     ' cuales son los sostenidos
     
End Sub

Sub CTRL1200(hmessages As hmenu) ' PORTIN EJEC
     '1200 seleccionar midiin PORTIN SELECCION INDIVIDUAL
     ' SACAMOS LA MULTIPLE SERIA ENGORROSA CON GETCHECK
     ' HAREMOS SELECCION MULTIPLE CON LA LISTA EN UN FUTURO MEDIATO!!!
     ' <== Seleccionar  Puertos MIDI-IN
     ' POR AHORA tanto de grabacion como ejecucion grab y ejec
     ' seleccion de portin , 2:portin. ntkp:salida
     ' ->  npi: numero port entrada DIFERENCIA PARA ABAJO
     ' portsin es la cantidad de ports que hay de entrada
     ' seleccionamos un port de entrada para cada track de ejecucion
     ' como pensamos por ahora que hay un solo usuario ejecutando ese port se usara para todos
     ' los tracks pero probarmos usar distintos solo que no tengo 2 port sanos para probar en este momento
     ' el port de la tarjeta no anda y estoy entrando por USB midi cable
     ' portin  'GLOBAL ULTIMO PUERTO IN SELECCIONADO, por omision el cero
     ' si solo hay ejecuciones .....
     ' 25-09-2024 no monitoreaba port de grabacion cbxgrab
''faltaba el caso de tocar sin ninguna pista el teclado
     Print #1,"CTRL1200  ntkp",ntkp
     Dim As Integer miport =2, pis=0,num=0,k
     If PISTASEJECSELECCIONADA=1 Then
          For k=1 To 32
               If CheckBox_GetCheck( cbxgrab(k))= 1  Then ' TOMA LA PRIMERA Y SE VA
                    ntoca=k
                    pis=k
                    Exit For ' TOMA LA PRIMERA Y SE VA PERO SI TENGO MAS SELECCIONADAS selportEjec LAS CAMBIARA
               End If
          Next k
          
          If pis=0 Then
               Exit Sub
          End If
          
          Print #1, "1] case 1200 portin, ntkp  ", portin, ntkp
          selportEjec (miport,pis ) ' fix 13-03-23 enviamos el track es una seleccion para ese track
          Print #1, "2] case 1200 portin, ntkp  ", portin, ntkp
          
          pmEj(pis).portin=CUByte(portin) ' evitamos el cero
          tocaparam(pis).portin=pmEj(pis).portin
          ntoca=pis '20-12-2024

          
     End If
     
     
     If PISTASROLLSELECCIONADA=1 Then
          For k=1 To 32
               If  CheckBox_GetCheck( cbxnum(k))= 1  Then
                    ntk=k
                    pis=k
                    Exit For ' TOMA LA PRIMERA Y SE VA PERO SI TENGO MAS SELECCIONADAS selport LAS CAMBIARA
               End If
          Next k
          
          
          If pis=0 Then
               Exit Sub
          End If
          selport (miport ) ' 10-11-2025 apuntaba a ejec corregido
          pmTk(pis).portin=CUByte(portin) ' evitamos el cero
          Print #1,"PIS, pmTk(pis).portin ";PIS, pmTk(pis).portin
          ntk=pis
     End If
     
     HabilitarMIDIIN = HabilitarMIDIIN + 1
     If HabilitarMIDIIN=2 Then
          ' habilito abrir portin 1092
          HabilitarMIDIIN = 0
          SetStateMenu(hmessages,1092,0)
          SetStateMenu(hmessages,1093,0)
          
     End If
     
     
End Sub

Sub CTRL1204(hmessages As hmenu) 'Seleccionar      Puertos MIDI-OUT PARA EJECUCIONES
     ' seleccion de portout , 1:portout. ntkp:salida
     ' ->  npo: numero port salida
     ' portsin es la cantidad de ports que hay de entrada
     Dim pis As Integer
     pis=GetItemListBox(PISTASEJECUCIONES) +1 ' DEVUELVE A PARTIR DE CERO
     ntkp =pis
     
     Print #1,"PISTA PIS NTKP",PIS,NTKP
     If ntkp=0 And  tocaparam(pis).nombre="" Then
          Exit Sub
     End If
     
     selportEjec (1,ntkp )
     Print #1, "portout, ntkp ",portout, ntkp
     
     ' control de portin ,si hay un track de ejec seleccionado le asignamos este portout
     ' podemos asignar muchos a la vez (lalista de la izquiera va de 1 a 32
     ' lalista de la derecha de 33 a 64 para tener todo en un solo  vector
     ' pmtk )
     pmEj(pis).portout=CUByte(portout)
     tocaparam(pis).portout=CUByte(portout)
     HabilitarMIDIIN = HabilitarMIDIIN + 1
     If HabilitarMIDIIN=2 Then
          ' habilito abrir portin 1092
          HabilitarMIDIIN=0
          SetStateMenu(hmessages,1092,0)
          SetStateMenu(hmessages,1093,0)
     End If
     
End Sub
Sub CTRL1205 () 'Abrir      Puerto MIDI-OUT EJECUCIONES
     '------------ABRIR PORT DE SALIDA ---<<<<< EJECUCIONES de la lista
     ' DERECHA E IZQUIERDA O SEA EJECUCION ES POR MIDI-IN O POR SECUECNIA
     ' ROLL O TRK. NO SE ABREN PORTS  DE UN ARCHIVO DE EJEC CARGADO
     ' PARA ELLO SE USAN LOS BOTONES DE ABAJO POR SI SE QEIREN AGREGAR,,
     ' AR ALLUEGO GRABARLOS COMO NUEVOS EN EL ARCHIVO DE EJECUCIONES
     Print #1,"abriendo port....si no se selecciona previamnete toma cero"
     Dim As Integer k1=0,k2=0,pis=0,resultado
     ' CBXEJEC Y CBXGRAB PERTENECEN A LA MISMA LISTA DE LA DERECHA EJECUCIONES
     ' EJECUTAR O GRABAR ya  sea para play o teclado midi in el port out
     ' de la pista debe abrirse
     ' FALTARIA MOSTRAR QUE OUT ESTAN ABIERTOS A DOS COLUMNAS DANDO QUE
     ' PISTAS LO USAN, SI NINGUNA PISTA USA UN PORT OUT PODRIAMOS CERRARLO
     ' AUTOMATICAMENTE?? PULSANDO UN BOTON VEIFICACION PORT OUT
     
     pis=GetItemListBox(PISTASEJECUCIONES) +1 ' DEVUELVE A PARTIR DE CERO
     If pis =0 And tocaparam(pis).nombre= "" Then
          Exit Sub
     End If
     ''  ntkp =pis
     
     k1=CInt(tocaparam(pis).portout)
     k2=CInt(pmEj(pis).portout)
     If k1 <> k2 And tocaparam(pis).nombre <> "" Then ' algo anda mal
          Print #1, "inconsistencias k1<>k2 en port out no se cierra nada"
          Exit Sub
     End If
     Print #1,"midiout ",k1, *nombreOut(k1)
     resultado=CheckPortout(k1)
     If resultado=0 Then
          Print #1,"Port usando en Play teclado ",k1
          Print #1,"-------------------------------------"
     Else
          ' el portsal de rtmidi empieza desde cero luego le resto 1
          'ntoca es la  pista ejec que se esta grabando global entera
          ' en este caso recorremos el vector o sea ntoca=i
          ' aca estamos cargando un archivo ntoca o lo estamos construyendo ???
          ' si se esta cargando debe estar en el archivo la informacion
          ' y la recuperamos ,,   por cargamidiin tenemos que
          '     pmTk(ntkp+32).portout= tocaparam(ntkp).portout
          '      pmTk(ntkp+32).portin= tocaparam(ntkp).portin
          '      pmTk(ntkp+32).patch = tocaparam(ntkp).patch
          '      pmTk(ntkp+32).canalsalida=tocaparam(ntkp).canal
          '      pmTk(ntkp+32).MaxPos=tocaparam(ntkp).maxpos
          ' si ntkp > 1 puede ser que se haya cargado sino se esta creando
          ' NO ABRE PUERTOS NI AJUSTA PARA METROS SI ES ALGO CARGADO
          ' ESO SE HARA EN LA PARTE INFERIOS PORTSAL PATCH CANAL ETC
          '  If (i <= ntkp Or i <= ntoca) And  EJECCARGADA=FALSE  Then '30-09-2024
          '   ChangeProgram ( tocaparam(i).patch, tocaparam(i).canal, tocaparam(i).portout-1)
          '  EndIf
          
          Print #1,"USANDO PORT DE MICROSOFT ",*nombreOut(k1)
     End If
     
End Sub

Sub CTRL1206()
     ' OJO CIERRA PARA TODAS LAS PISTAS
     'Cerrar  Puerto MIDI-OUT en una pista de ejecucion play por el usuario
     'este cierre es para finalizar el uso de un dispositivo en una pista dada
     ' pero  como el dispo  es unico si lo cierro, lo estoy cerrando para todas
     ' las pistas otra cosa seria asignar otro midi-out a la pista sin cerrar
     ' por si lo usa otra pista
     
     Dim pis As Integer
     pis=GetItemListBox(PISTASEJECUCIONES) +1 ' DEVUELVE A PARTIR DE CERO
     If pis =0 And tocaparam(pis).nombre= "" Then
          Exit Sub
     End If
     
     
     Dim k1 As Integer
     k1=pmEj(pis).portout
     Print #1,"midiout ",k1, *nombreOut(k1)
     alloff( pmEj(pis).canalsalida,k1 )
     listoutAbierto(k1)=0
     close_port midiout(k1)
     
     
End Sub

Sub CTRL1207(pis As Integer )
''LO DEJA CARGADO EN ROLL GRAFICO PREVIAMENTE ABIERTO Y EL USUARIO SE  ENCARGA DE GRABAR LA PISTA
'' A RTK O ROLL COMO PREFIERA...
''--------------------------------------------------------------------------------------- 
   'OK PARA TICKS convierte .ejec a .roll pasando por rtk seleccionada
     ' LA GRABACION NO GRABA EL FIN DEÑ SONIDO  ONOFF=1  Y ACA SOLO AGREGA EL FINAL DEL ARCHIVO Y SI ES GRANDE
     '  EL OFF1 DEL CIEERRE POR 182 TARDA MUCHO
     ' SOLUCIONES 1) SI LA NOTA DURA MAS  DE UNAREDONDA 1 SE APAGA
     ' 2) AL GRABAR TRATAR DE DETECTAR ESTE DEFECTO..
     ' UNO SOLO !!! PORQUE LOS PASA A ROLL GRAFICO EN MEMORIA DE AHI LUEGO HAY QUE GRABARLO A DISCO
     ' COMO ROLL O RTK SEGU NSE DESEE
     ' copia 1ero a Track(0) la correspondiente a Roll
     ' luego en memoria convierte a Roll y lo muestra en el grafico
     ' pero no graba nada a disco,,,
     ' ahora le pasamos el nro de pista , si no le pasamos nada usa el codigo viejo
     ' y toma el item de la lista box seleccionada
     On Local Error Goto fail
     
     ' volcamos tempo a Roll el temp oajsutado por el usario tirmpoPatron
     If pis=0 Then ' no vino nada de la otra rutina invocante....ctrl1208
          pis=GetItemListBox(PISTASEJECUCIONES) +1 ' DEVUELVE A PARTIR DE CERO
          Print #1,"pista que va a convertir ";pis
          If pis =0 Then
               Exit Sub
          End If
          
     End If
     
     
     Dim As String  nombreTrack
     Dim As Integer c144,c128, ultimoOn,ultimoOff
     Dim As Integer i1,i2,i3,j1,on1, off1,cuentatick,maxposTrack, n1,n1old
     ''' KOKITO  esto hay que cambiar debe tomar el tick del archivo o del usuario
     Dim As Double  Tick5mseg = 0.005208325 'seg 5 miliseg.. para I=240 o seria una semifusa a 750 bpm
'' esos 5mseg seria la mitad de la figura mas chica y a 240 bpm semi garrapatea  que no se usa por
'' ende podemos decir que esta grabacion soporta semifusa hasta bpm
'' 10 mseg son la mas chica a 60 bpm un tresillo de semi garrapatea , a 240 la mas chica seria 2.5 mseg
'' pero el tresillo semifusa a 60bpm es 0.041666 41 mseg, o sea a 240
'' el tresillo de semifusa sera 10 mseg, al doble 480 sea de 5 mseg,,
'' conclusion 5 mseg son la 3era parte de un tresillo de semifusa a 480 bpm!!  
     Dim As UByte   dato1,dato2, dato3
     Dim As Double  mitimer=0,deltatime=0
     Dim As UByte   monitornota
     
     'Dim As mididat flujo (1 To tocaparam(pis).maxpos)
     
     
     nombreTrack=tocaparam(pis).nombre
     maxposTrack=tocaparam(pis).maxpos
     Print #1,"nombreTrack ";nombreTrack
     Print #1,"maxposTrack ";maxposTrack
     MaxPos=maxposTrack
     
     'deberia definir maxposTrack+6 pero ya pongo as capacidad por si se quiere cargar mas notas
     ReDim (Track(0).trk ) (1 To maxposTrack*2 ,1 To lim3)
     
     
     
     i1=0
     Do
          i1=i1+1
          dato1=Toca(pis).trk(i1).modo
          dato2=Toca(pis).trk(i1).nota
          dato3=Toca(pis).trk(i1).vel
          
          Select Case  dato1
          Case 1, 0
               n1=n1+1
               '     deltatime=deltatime +Tick5mseg ' milisegundos PARA USAR DurXtick
               '     cuentatick=cuentatick+1  'es i1 para moverme en la pantalla esa cantidad de ticks
               
               Track(0).trk(i1,1).onoff=0
               Track(0).trk(i1,1).nota=0 'es PianoNota
               Track(0).trk(i1,1).vol=0
               Track(0).trk(i1,1).dur=0
               
               
               '           flujo(i1).estado=0
               '           flujo(i1).nota=0
               '           flujo(i1).vel=0
               '           flujo(i1).indiceX=i1
               
          Case 144 ' on
               c144=c144+1
               ultimoon=n1
               If n1=n1old Then
                    i2=i2+1
               Else
                    i2=1
               End If
               Track(0).trk(i1,i2).onoff=2
               Track(0).trk(i1,i2).nota=dato2 'es PianoNota
               Track(0).trk(i1,i2).vol=dato3  'velocidad
               Track(0).trk(i1,i2).dur=185 ' " N " no conosco todavia la duracion
               '           flujo(i1).estado=2
               '           flujo(i1).nota=dato2
               '           flujo(i1).vel=dato3
               '           flujo(i1).indiceX =i1
               '           flujo(i1).indiceY =i2
               n1old=n1
          Case 128 'off
               ultimooff=n1
               c128=c128+1
               If n1=n1old Then
                    i2=i2+1
               Else
                    i2=1
               End If
               
               Track(0).trk(i1,i2).onoff=1
               Track(0).trk(i1,i2).nota=dato2 'es PianoNota
               Track(0).trk(i1,i2).vol=dato3
               Track(0).trk(i1,i2).dur=183
               n1old=n1
               '           flujo(i1).estado=1
               '           flujo(i1).nota=dato2
               '           flujo(i1).vel=dato3
               '           flujo(i1).indice=i1
               '           flujo(i1).deltatime=deltatime
               '           deltatime=0
               
               '           ' duracion aproximada
               '           Dim pasos As Integer
               '           For k1 As Integer =1 To 180
               '             pasos = DurXTick(k1)
               '             If pasos <= cuentatick*1.01 and pasos >= cuentatick * 0.90 Then
               '              Track(0).trk(i2,1).dur=pasos ''hay q ubicar i2
               ' vale para melodia falta para acorde
               '             EndIf
               '           Next k1
               '           cuentatick=0
          End Select
          
          ' casillas de columna sin dato se resetean
          For j1=1 To lim2 ' decia lim2 porque,,
               If Track(0).trk(i1,j1).nota = 0 And Track(0).trk(i1,j1).dur <182    Then
                    Track(0).trk(i1,j1).nota = 181
                    Track(0).trk(i1,j1).dur  = 0
                    ' Track(0).trk(i1,j1).canal = 0
                    ' Track(0).trk(i1,j1).vol  = 0
                    
               End If
          Next j1
          
          If  i1=maxposTrack Then
               For i1=maxposTrack To maxposTrack +1
                    For j1=1 To lim2 ' decia lim2 porque,,
                         If Track(0).trk(i1,j1).nota = 0 And Track(0).trk(i1,j1).dur <182    Then
                              Track(0).trk(i1,j1).nota = 181
                              Track(0).trk(i1,j1).dur  = 0
                              
                              '    Track(0).trk(i1,j1).canal = 0
                              '    Track(0).trk(i1,j1).vol  = 0
                         End If
                    Next j1
               Next i1
               
               i1=i1-1  ' +1 sino quedaria en +7
               Track(0).trk(i1,1).onoff=0
               Track(0).trk(i1,1).nota=0 'es PianoNota
               Track(0).trk(i1,1).vol=0
               
               If c144 <> c128 Then ' falta off1 seguramente
                    If ultimoOff - ultimoOn < 0 Then ' falta un off1
                         ' agrega el 182 despues del ultimo on mas una redonda PPQN*4
                         i3=ultimoOn + 4*PPQN
                         Track(0).trk(i3,1).dur=182 ' esto funcionaria aunque no haya off1
                         '  este algoritmo sirve tambien para play!
                    End If
               Else
                    Track(0).trk(i1,1).dur=182
               End If
               Exit Do
          End If
          
     Loop
     
     titulosTk(0)=nombreTrack
     pmTk(0).MaxPos = maxposTrack +1
     pmTk(0).desde = 4  'VER SI TOMAMOS LA Q ELIGE EL USUARIO
     pmTk(0).hasta = 8  ' " " " " " "
     pmTk(0).posn=2
     pmTk(0).canalsalida=pmEj(pis).canalsalida
     pmTk(0).portout=pmEj(pis).portout
     pmTk(0).patch=pmEj(pis).patch
     pmTk(0).tipocompas =pmEj(pis).TipoCompas
     pmTk(0).tiempopatron = pmEj(pis).tiempopatron
     
     'pmTk(0).desde = pmEj(pis).desde
     'pmTk(0).hasta = pmEj(pis).hasta
     'pmTk(0).NB = pmEj(pis).NB
     'pmTk(0).NA = pmEj(pis).NA
     'pmTk(0).MaxPos =maxposTrack +1
     
     'pmTk(0).notaold = pmEj(pis).notaold
     pmTk(0).Ticks  = pmEj(pis).Ticks
     pmTk(0).patch  = pmEj(pis).patch
     pmTk(0).notaescala = pmEj(pis).notaescala
     pmTk(0).tipoescala = pmEj(pis).tipoescala
     pmTk(0).alteracion  = pmEj(pis).alteracion
     pmTk(0).fechasPistas = pmEj(pis).fechasPistas
     pmTk(0).canalsalida  = pmEj(pis).canalsalida
     pmTk(0).canalentrada = pmEj(pis).canalentrada
     pmTk(0).portout   = pmEj(pis).portout
     pmTk(0).zona1   = pmEj(pis).zona1
     pmTk(0).zona2   = pmEj(pis).zona2
     pmTk(0).nroRep  = pmEj(pis).nroRep
     pmTk(0).portin  = pmEj(pis).nroRep
     pmTk(0).tipoCompas = pmEj(pis).tipoCompas
     pmTk(0).ejec  = pmEj(pis).ejec
     pmTk(0).vol   = pmEj(pis).vol
     pmTk(0).tiempopatron = pmEj(pis).tiempopatron
     pmTk(0).pan     = pmEj(pis).pan
     pmTk(0).Eco     = pmEj(pis).Eco
     pmTk(0).Coro    = pmEj(pis).Coro
     pmTk(0).ajuste  = pmEj(pis).ajuste
     pmTk(0).sonido  = pmEj(pis).sonido
     pmTk(0).vibrato = pmEj(pis).vibrato
     pmTk(0).canalx  = pmEj(pis).canalx
     pmTk(0).pitchbend = pmEj(pis).pitchbend
     pmTk(0).orden     = pmEj(pis).orden
     
     
     
     
     Track(0).trk(1,1).nnn =tocaparam(pis).patch
     pmTk(0).patch=tocaparam(pis).patch ' 06-11-2025
     Track(0).trk(1,1).ejec = 1 ' marca indica que esta secuencia viene de una ejecucion
     pmTk(0).ejec=1 ' 06-11-2025
     '''=>> ACA PODRIAMOS GRABAR EL TRACK DIRECTO A DISCO SIN PASAR POR ROLL
''este  track a Roll es para el caso que se esta convirtiendo una sola ejec puntual
'' y es necesaria que una ve convertido se lo vea en Roll grafico.
       TrackaRoll (Track(), 0 , Roll,"CTRL1207") '' "CTRL1207" FUNCION NO IMPLEMENTADA VER QUE ERA ESO
       ROLLCARGADO=TRUE
       NADACARGADO=FALSE
''LO DEJA CARGADO EN ROLL GRAFICO PREVIAMENTE ABIERTO Y EL USUARIO SE  ENCARGA DE GRABAR LA PISTA
'' A RTK O ROLL COMO PREFIERA...
     ' grabamos el Track a disco tambien
     
     nombre=nombreTrack  ' TERMINARA EN EJEC 26-03-2025
     
     
     Exit Sub
     
     fail:
     Dim errmsg As String
FILEFLUSH(-1)
     If  Err > 0 Then
          errmsg = "FAIL Error CTRL1207 " & Err & _
          " in function " & *Erfn & _
          " on line " & Erl & " " & ProgError(Err)
          Print #1, errmsg
     End If
     
End Sub
'----------------------------------------
Sub CTRL1208() 
''PASA UNA POR UNA CADA EJEC YA LA GRABA A RTK SIN PASAR POR ROLLGRAFICO 
''-------------------------------------------------------------------------------------

'NUEVA PARA TICKS convertir .ejec a .rtk
     ' ESTA RUTINA SE PODRIA REESCRIBIR PAR ACONVERTIR DE EJEC A RTK DIRECTO SIN PASAR
     ''POR ROLL
     Dim k1 As Integer
     For k1=1 To tocatope
'estoy pasando por Roll sin necesidad           
          If   CheckBox_getCheck (cbxejec(k1)) = 1 Then
               Print #1,"1 LLAMA A CTRL1207 "
' aca se obtiene rtk y se lo pasa a roll solo para verlo en pantlla
               CTRL1207(k1) ' aca tengo a RTK de  esa ejec cargado
               Print #1,"2 SALIO DE CTRL1207"
               ' debo ejecutar grabar Roll=>rtk de grafico para volcar ese roll a disco
               nombre=titulosTk(0)
               Print #1,"3 nombre ejec iluminado a convertir "; nombre
'''y luego se lo vuelve a pasar a Track ...no hace falta aldope en fin lo debo ajustar
         GrabarRollaTrack(1,k1,"grabartrkcancion")
          End If
          
     Next k1
     
     Print #1, "4 SALIO DE CTRL1208 "
End Sub

Sub  CTRL1209( K1 As Integer)
'1) HAY QUE LLENAR TOCAPARAM TOCAPARAM2 Y TOCA CON LOS DATOS DE RTK O ROLL ESTOS SERIAN COMO
''EL VECTOR CargaIn  QUE HABIA LLENADO MYCALLBACK DESDE UNA EJECUCION MIDI
' O SEA SIMULAMOS UNA CARGA DE TOCA COMO SI VINIESE DE CargaIn
' hay que llenar tocaparm tocaparm2 y toca con los datos de rtk o roll , como si
' roll o rtk fuese el cector CargaIn. Primero podriamos ca<rgar CargaIn con Rtk
' pero Ejec se graba desde tocaparam no hace falta pasar por CargaIn salvo que sea mas facil

CONVERTIR_A_EJEC =TRUE




End Sub
 
'---------------------------------------------------------------------
Sub  CTRL1210() ''CONVERTIR .RTK o roll A .EJEC
' debo mover rtk a tocaparam o directo a ejec
 Dim As Integer k1,lim=Tope   ' tope seria con una cancion cargada peri si no lo hay tope vale 0
 If lim=0 Then lim=1 EndIf
     For k1=1 To lim  ' el tope de rolls que existen cargados
          
          If   CheckBox_getCheck (cbxnum(k1)) = 1 Or lim=1 Then
               Print #1,"1 LLAMA A CTRL1209 " 
               CTRL1209(k1) ' aca tengo a ejec de ese Rtk o roll  cargado armar tocaparam
               Print #1,"2 SALIO DE CTRL1209"
               ' debo ejecutar grabar Ejec  a disco
               nombre=titulosTk(0) '' ntk siempre es cero porque convierto lo que esta en grafico
' y en el, estoy viendo Roll y su copia Track(0) internamnete, en la lista estan trak 1 a 32 que
' se van copiando a track(0) al dar TAB y navegar por los tracks
               Print #1,"3 nombre ejec roll o rtk iluminado a convertir "; nombre
          
          '--> GrabarMidiIn  ' para esto debo armar tocaparam...
          End If
          
     Next k1
     
     Print #1, "4 SALIO DE CTRL1208 "


End Sub
Sub cancelCallback()

  For  i As Short =1 To 32
     cancel_callback(midiin(pmTk(i).portin )) ' porque lso port fisicos empiezan desde cero
     listinAbierto( pmTk(i).portin) = 0
     close_port (midiin(pmTk(i).portin))
  Next i
End Sub 
'--------------------
Sub CTRL1216() ' basado en 1092
'cancelar todo los callbacks si los hubiera
     If teclado=1 Then 
        cancelCallback()''' REVISAR SI APLICA
        teclado=0
     EndIf 
     Sleep 10
     Dim As UByte portin1216, portout1216
     GrabarMidiExterno=GrabarMidiMultipista      

        portin1216  = tocaparam(1).portin ' PREVIAMENTE SELECCIONADO
        portout1216 = tocaparam(1).portout ' PREVIAMENTE SELECCIONADO
        ntoca=1
        portsal=portout1216
        instru=CInt(tocaparam(1).patch)'' 0 a 32 canales

        
'------------------------
     Print #1,"listinAbierto( portin1216) ",listinAbierto( portin1216)
     Print #1,"listInCreado(portin1216) ",listInCreado(portin1216)
     If  listinAbierto( portin1216) = 0 Then
          If listInCreado(portin1216)  = 0 Then
               midiin(portin1216) = rtmidi_in_create_default()
               listInCreado(portin1216)  =1
          End If
          Print #1,"abriendo portin y call back",*nombrein( portin1216 )
          '' messageCallback(3)=127
          open_port (midiin(portin1216 ), portin1216, *nombrein( portin1216 ) )
'''ver si debo usar otro pmsgCallBack o definir uno nuevo, creo puedo usar
'' el mismo ya que voy a cerrar  todos los otros callbacks que haya
'' es donde deja los mensajes...si podemos usar el emismo
          set_callback midiin(portin1216 ), @extcallback, pmsgCallBack
          ' por ahora iognoramos otros tipsod de mensaje
          ''              rtmidi_in_ignore_types  (midiin(portin1092 ), 1, 2, 4)
          teclado=2 ' el 1 seria para indicar callback de grabacion de performance usuario
' el 2 es para el caso de grabacion por midi desde otro software o performance
''  de varias personas tocando al mismo tiempo.....¿?
          listinAbierto( portin1216) = 1
          
     End If



End Sub

'---------------------------------------------------------------------
Sub CTRL1230() '' entrenar oido y afinar la voz, la meta es lograr un unisono
     ' con sonidos puros sinusoidales sin armonicos que puedan confundir
     ' pondre los 88 sonidos de un piano con sus letras C C# D D#...ETC PAR CADA OCTAVA
     Dim As Integer largo, orig,ticks,altov, REPE=0
     largo=ANCHO*3/4
     orig=largo
     
     Dim As Integer ANCHOWIN, PANTALLAX=GetSystemMetrics(SM_CXSCREEN),volume
     Dim As Integer HABILITA6=0
     ANCHOWIN=ANCHO*4/5
     'NOTAS MIDI     OCTAVA DO CENTRAL ES EL 60 ENTR LA 3ER Y 4T LINEA DE UN PENTTAGRAMA
     '       -1    0     1      2      3      4      5      6      7      8    9     10 
     'Do     C     0     12     24     36     48     60     72     84     96   108   120
     'Do#    C#    1     13     25     37     49     61     73     85     97   109   121
     'Re     D     2     14     26     38     50     62     74     86     98   110   122
     'Re#    D#    3     15     27     39     51     63     75     87     99   111   123
     'Mi     E     4     16     28     40     52     64     76     88     100  112   124
     'Fa     F     5     17     29     41     53     65     77     89     101  113   125
     'Fa#    F#    6     18     30     42     54     66     78     90     102  114   126
     'Sol    G     7     19     31     43     55     67     79     91     103  115   127
     'Sol#   G#    8     20     32     44     56     68     80     92     104  116
     'La     A     9     21     33     45     57     69     81     93     105  117
     'La#    A#    10    22     34     46     58     70     82     94     106  118
     'Si     B     11    23     35     47     59     71     83     95     107  119
     
     'La4=69
     Dim As Integer oldX=ANCHO/5, oldy=ALTO/4
     Dim As Double frec
     hwndSndPuros=OpenWindow("NOTAS PURAS SINUSOIDALES, En Roll Grafico el C4 central de aca es el C5<]",oldX,oldY,ANCHOWIN,ALTO/2, WS_OVERLAPPED Or WS_SYSMENU  Or WS_MINIMIZEBOX Or WS_VISIBLE  , WS_EX_TOPMOST)
ImageGadget(IMAGE_FIGVOZ,ANCHO*2/5,1,800,800,Load_image(ROLLDIR+"recur\RANGOS_VOCALES.jpg"))
     'ESTA ES SIZABLE'hwndMEDIA=OpenWindow("AUDIO MP3, WAV",0,ALTO*5/6,ANCHO,ALTO/6,WS_OVERLAPPEDWINDOW Or WS_VISIBLE, WS_EX_TOPMOST)
     
     'altov=30 1,100,30
     ' octava 1
     /'
     ButtonGadget( 0, 130,30,30,30,"C-1")
     ButtonGadget( 1, 160,10,30,30,"C#")
     ButtonGadget( 2, 190,30,30,30,"D")
     ButtonGadget( 3, 220,10,30,30,"D#")
     ButtonGadget( 4, 250,30,30,30,"E")
     ButtonGadget( 5, 280,30,30,30,"F")
     ButtonGadget( 6, 310,10,30,30,"F#")
     ButtonGadget( 7, 340,30,30,30,"G")
     ButtonGadget( 8, 370,10,30,30,"G#")
     ButtonGadget( 9, 400,30,30,30,"A")
     ButtonGadget(10, 430,10,30,30,"A#")
     ButtonGadget(11, 460,30,30,30,"B")
     
     
     ButtonGadget(12, 130,70,30,30,"C0")
     ButtonGadget(13, 160,50,30,30,"C#")
     ButtonGadget(14, 190,70,30,30,"D")
     ButtonGadget(15, 220,50,30,30,"D#")
     ButtonGadget(16, 250,70,30,30,"E")
     ButtonGadget(17, 280,70,30,30,"F")
     ButtonGadget(18, 310,50,30,30,"F#")
     ButtonGadget(19, 340,70,30,30,"G")
     ButtonGadget(20, 370,50,30,30,"G#")
     ButtonGadget(21, 400,70,30,30,"A")
     ButtonGadget(22, 430,50,30,30,"A#")
     ButtonGadget(23, 460,70,30,30,"B")
     
     ButtonGadget(24, 130,110,30,30,"C1")
     ButtonGadget(25, 160,90,30,30,"C#")
     ButtonGadget(26, 190,110,30,30,"D")
     ButtonGadget(27, 220,90,30,30,"D#")
     ButtonGadget(28, 250,110,30,30,"E")
     ButtonGadget(29, 280,110,30,30,"F")
     ButtonGadget(30, 310,90,30,30,"F#")
     ButtonGadget(31, 340,110,30,30,"G")
     ButtonGadget(32, 370,90,30,30,"G#")
     ButtonGadget(33, 400,110,30,30,"A")
     ButtonGadget(34, 430,90,30,30,"A#")
     ButtonGadget(35, 460,110,30,30,"B")
     '/
     Dim As String * 5 frecuencia="000.0"
     TextGadget  (2,10,10,520,40,"PULSAR UNA NOTA CANTAR UNA VOCAL HASTA LOGRAR UNISONO")
     '''ButtonGadget(1,200,45,180,40,"CUADRO RANGO VOCES")
     '''TextGadget  (89,280,380,50,40, frecuencia)
   ButtonGadget(3,   40,40,210,40,"DETENER SONIDO " + frecuencia )
   TextGadget  (91,  10,85,250,20,"ENTRE LA DURACION EN SEGUNDOS")
   StringGadget(90, 280,85,50,20,"60")
   ButtonGadget(4,  260,40,250,40," CARGAR SEGUNDOS "+ Format(SEGUNDOS,"000") )
   ''CreateWindowEx(3, "BUTTON", "DETENER SONIDO " + frecuencia, _
     ''Style Or WS_VISIBLE Or WS_CHILD , 40, 85, 210, 40,     hwndSndPuros, 0, 0, 0 )

          
     ButtonGadget(36, 130,140,30,30,"C2")
     ButtonGadget(37, 160,130,30,30,"C#")
     ButtonGadget(38, 190,140,30,30,"D")
     ButtonGadget(39, 220,130,30,30,"D#")
     ButtonGadget(40, 250,140,30,30,"E")
     ButtonGadget(41, 280,140,30,30,"F")
     ButtonGadget(42, 310,120,30,30,"F#")
     ButtonGadget(43, 340,140,30,30,"G")
     ButtonGadget(44, 370,120,30,30,"G#")
     ButtonGadget(45, 400,130,30,30,"A")
     ButtonGadget(46, 430,120,30,30,"A#")
     ButtonGadget(47, 460,140,30,30,"B")
     
     ButtonGadget(48, 130,200,30,30,"C3")
     ButtonGadget(49, 160,190,30,30,"C#")
     ButtonGadget(50, 190,200,30,30,"D")
     ButtonGadget(51, 220,190,30,30,"D#")
     ButtonGadget(52, 250,200,30,30,"E")
     ButtonGadget(53, 280,200,30,30,"F")
     ButtonGadget(54, 310,190,30,30,"F#")
     ButtonGadget(55, 340,200,30,30,"G")
     ButtonGadget(56, 370,190,30,30,"G#")
     ButtonGadget(57, 400,200,30,30,"A")
     ButtonGadget(58, 430,190,30,30,"A#")
     ButtonGadget(59, 460,200,30,30,"B")
     
     ButtonGadget(60, 130,260,30,30,"C4") ''C4 Central entre 3 y 4 lineas pentagrama
     ButtonGadget(61, 160,240,30,30,"C#")
     ButtonGadget(62, 190,260,30,30,"D")
     ButtonGadget(63, 220,240,30,30,"D#")
     ButtonGadget(64, 250,260,30,30,"E")
     ButtonGadget(65, 280,240,30,30,"F")
     ButtonGadget(66, 310,240,30,30,"F#")
     ButtonGadget(67, 340,260,30,30,"G")
     ButtonGadget(68, 370,240,30,30,"G#")
     ButtonGadget(69, 400,260,30,30,"A") ''La4=440hz
     ButtonGadget(70, 430,240,30,30,"A#")
     ButtonGadget(71, 460,260,30,30,"B")
     
     ButtonGadget(72, 130,320,30,30,"C5")
     ButtonGadget(73, 160,300,30,30,"C#")
     ButtonGadget(74, 190,320,30,30,"D")
     ButtonGadget(75, 220,300,30,30,"D#")
     ButtonGadget(76, 250,320,30,30,"E")
     ButtonGadget(77, 280,320,30,30,"F")
     ButtonGadget(78, 310,300,30,30,"F#")
     ButtonGadget(79, 340,320,30,30,"G")
     ButtonGadget(80, 370,300,30,30,"G#")
     ButtonGadget(81, 400,320,30,30,"A")
     ButtonGadget(82, 430,300,30,30,"A#")
     ButtonGadget(83, 460,320,30,30,"B")
     
     ButtonGadget(84, 130,380,30,30,"C6")
     ButtonGadget(85, 160,360,30,30,"C#")
     ButtonGadget(86, 190,380,30,30,"D")
     ButtonGadget(87, 220,360,30,30,"D#")
     ButtonGadget(88, 250,380,30,30,"E")
     
     
     
     Do
          oldY=ALTO*4/6
          event=WaitEvent()
          If Event=EventClose Then
                    If PlaySoundbuffer > 0 Then
                         PlaySound( NULL, NULL, SND_PURGE )
                         DeAllocate(PlaySoundBuffer)
                         PlaySoundBuffer=0
                    End If
               close_window(hwndSndPuros)
               Sleep 100
               Exit Do
          End If
          If event=EventGadget Then
               Select case EventNumber
               Case    36 To 88 '
  
           SetFocus(hwndSndPuros)
            frec=valorfrec(EventNumber) ' ve osi puedo hacer  acorde
                    threadTono= ThreadCall EmitirTono(valorfrec(EventNumber),SEGUNDOS)
            frecuencia= Format(frec,"00.0")
            ButtonGadget(3,   40,40,210,40,"DETENER SONIDO " + frecuencia )
               Case 3 'DETENER SONIDO
                    If PlaySoundbuffer > 0 Then
                         PlaySound( NULL, NULL, SND_PURGE )
                         DeAllocate(PlaySoundBuffer)
                         PlaySoundBuffer=0
                    End If
            ButtonGadget(3,   40,40,210,40,"DETENER SONIDO " + frecuencia )
               Case 4
        Dim v1 As string =   GetGadgetText(90) 
        SEGUNDOS=CInt(v1)
          
      ButtonGadget(4,260,40,250,40," CARGAR SEGUNDOS "+ Format(SEGUNDOS,"000") )
               End Select
          End If
          
          Sleep 10

     Loop
     
End Sub

Sub TocarIntervalo (nota As Integer, intervalo As integer)
  
  noteon CUByte(nota),80,0,0,1,1
  noteon CUByte(intervalo),80,0,0,1,1
  duracion (Timer , 1 ) ' 1 segundo
  noteoff CUByte(nota),40,0,0,1,1
  noteoff CUByte(intervalo),40,0,0,1,1

End Sub

Function rnd_range (first As Double, last As Double) As Double
    Function = Rnd * (last - first) + first
End Function
'-----------------------------------------------
Sub CTRL1231() ''' verificar verificado.. TERMINADO LO BASICO
' GENERA. MUETRA, REPITA ULTIMA , REPITA HSATA 12 ANTERIOERS Y VUELVE A PISAR
' pulsar boton arranque intervalos Comenzar 
' al azar elegir una nota pianonota tomarla como base
' construir elegir un intervalo al azar, clasificar cual es, guardarlo,  tocarlo
' pulsar boton para mostrar que intervalo era mostras las dos notas y su clasificacion
' pulsar boton arranque intervalos Comenzar
' volver a construir otro intervalo cuya nota base no sea la misma de antes
' y el intervalo sea diferente
' seguir asi sin repetir nota base ni intervalo
' pulsar boton de fin..
' 3 botones Comenzar , Mostrar , Finalizar
' un 4 boton que muestre las notas del intervalo base + intervlao (C---D) y la octava
' listo
     Dim As Integer largo, orig,ticks,altov, REPE=0,ANBTN=300,ANBTN2=400
     largo=ANCHO*3/4
     orig=largo
     
     Dim As Integer ANCHOWIN, PANTALLAX=GetSystemMetrics(SM_CXSCREEN),volume
     Dim As Integer HABILITA6=0
     ANCHOWIN=ANCHO*5/9

     Dim As Integer oldX=ANCHO/5, oldy=ALTO/4
     Dim As Double frec
     hwndSndPuros=OpenWindow("INTERVALOS AL AZAR ",oldX,oldY,ANCHOWIN,ALTO/2+30, WS_OVERLAPPED Or WS_SYSMENU  Or WS_MINIMIZEBOX Or WS_VISIBLE  , WS_EX_TOPMOST)
 
Dim As Integer notabase=0,  intervalo, cntgap=0
Dim As String intervalousado
Dim As Integer vec_inter(12,2) ' 12 intervalos de dos notas
Dim As Integer octava1  
Dim As Integer cifrada1
Dim As Integer octava2  
Dim As Integer cifrada2
   
ButtonGadget  (105, 30,30,ANBTN2,400,,BS_GROUPBOX)
  ButtonGadget(3,  40,40,130,40,"COMENZAR " +Str (cntgap), BS_AUTORADIOBUTTON  )
SetGadgetFont(3,CINT(LoadFont("consolas bold",13)))
  ButtonGadget(4,  190,40,210,40," MOSTRAR INTERVALO " +Str (cntgap), BS_AUTORADIOBUTTON  )
SetGadgetFont(4,CINT(LoadFont("consolas bold",13)))

   ButtonGadget ( 90,100, 95, ANBTN,20,"REPETIR EL ULTIMO "+Str (cntgap), BS_AUTORADIOBUTTON )

   SetGadgetstate(90,BTN_LIBERADO)
    
 
   ButtonGadget  ( 91,100,120, ANBTN,20,"REPETIR INTERVALO 01", BS_AUTORADIOBUTTON  )
   ButtonGadget  ( 92,100,145, ANBTN,20,"REPETIR INTERVALO 02", BS_AUTORADIOBUTTON  )
   ButtonGadget  ( 93,100,170, ANBTN,20,"REPETIR INTERVALO 03", BS_AUTORADIOBUTTON  )
   ButtonGadget  ( 94,100,195, ANBTN,20,"REPETIR INTERVALO 04", BS_AUTORADIOBUTTON  )
   ButtonGadget  ( 95,100,220, ANBTN,20,"REPETIR INTERVALO 05", BS_AUTORADIOBUTTON  )
   ButtonGadget  ( 96,100,245, ANBTN,20,"REPETIR INTERVALO 06", BS_AUTORADIOBUTTON  )
   ButtonGadget  ( 97,100,270, ANBTN,20,"REPETIR INTERVALO 07", BS_AUTORADIOBUTTON  )
   ButtonGadget  ( 98,100,295, ANBTN,20,"REPETIR INTERVALO 08", BS_AUTORADIOBUTTON  )
   ButtonGadget  ( 99,100,320, ANBTN,20,"REPETIR INTERVALO 09", BS_AUTORADIOBUTTON  )
   ButtonGadget  (100,100,345, ANBTN,20,"REPETIR INTERVALO 10", BS_AUTORADIOBUTTON  )
   ButtonGadget  (101,100,370, ANBTN,20,"REPETIR INTERVALO 11", BS_AUTORADIOBUTTON  )
   ButtonGadget  (102,100,395, ANBTN,20,"REPETIR INTERVALO 12", BS_AUTORADIOBUTTON  )

   For i As Short=90 To 102
SetGadgetFont(i,CINT(LoadFont("consolas bold",13)))
   Next i


   TEXTGadget  (103,135+ ANBTN,95, ANBTN2,40, "          " )
   TEXTGadget  (104,135+ ANBTN,120, ANBTN2,40, "          " )
   TEXTGadget  (106,135+ ANBTN,140, ANBTN2,40, "          " )

   SetGadgetFont(103,CINT(LoadFont("consolas bold",14)))
   SetGadgetFont(104,CINT(LoadFont("consolas bold",14)))
   SetGadgetFont(106,CINT(LoadFont("consolas bold",14)))

' hay 12 entrenotas. Pero entre notas de una escala mayor son 7  
 'tomadno solo las teclas blancas en escala mayor de C

Dim As Integer CANDADO=0
Dim As Double tiempo1, tiempo2
tiempo1=Timer
Do
   event=WaitEvent()
          If Timer -tiempo1 < 0.400  Then
             candado=1
             event=0
          Else
             candado=0
          EndIf
          If Event=EventClose Then
              close_window(hwndSndPuros)
              Exit Do
          EndIf

          If EventLBDOWN   Then
            
            Select case EventNumber
              Case  3 ' CREAR INTERVALO
                If  candado=0 then
' NOTA BASE AL AZAR ENTRE notas 48 Y 72 OCTAVAS CENTRALES CLAVE SOL Y FA
                  SetGadgetText(103, "          " )
                  SetGadgetText(104, "          " )
                  SetGadgetText(106, "          " )


                   Randomize
                  notabase = Int(rnd_range(48, 72))
                  If cntgap =99 Then cntgap=0 EndIf 
                  cntgap=cntgap+1
                 SetGadgetText(3, "COMENZAR " +Str (cntgap))
''SACAMOS LOS UNISONOS... ¿?..SI
           intervalo=1 
                 Do While intervalo=1      
                 intervalo= Int(Rnd * 12) + 1
                 Loop 
                 intervalousado=intusado(intervalo)
                 vec_inter(cntgap, 1)=notabase
                 vec_inter(cntgap, 2)=notabase + intervalo -1
                 TocarIntervalo (vec_inter(cntgap, 1),vec_inter(cntgap, 2))
                 If cntgap=12 Then
                    cntgap=99
                 EndIf
                 tiempo1=Timer
              EndIf
 
'''Print #1,"notabase ";notabase
               Case  4 ' MOSTRAR INTERVALO
      
''OCTAVA -> PARTE ENTERA (NOTABASE/12) -1
''NOTA CIFRADA ->  PARTE DECIMAL * 12 +1
               If cntgap=99  Then cntgap=12 EndIf
               If cntgap >0 Then 
                 SetGadgetText(4, "MOSTRAR INTERVALO " +Str (cntgap))
                 octava1 = Int (notabase/12) -1 
                 cifrada1= (notabase/12 - Int (notabase/12) )*12 +1
                 octava2 = Int ((notabase+intervalo-1)/12) -1 
                 cifrada2= ((notabase+intervalo-1)/12 - Int ((notabase+intervalo-1)/12) )*12 +1

                 SetGadgetText(103, "Nro Teclas "+ Str(notabase)+ " " +Str (notabase+intervalo-1) )
                 SetGadgetText(104, "Salto Semitonos = " + Str (intervalo-1) )
                 SetGadgetText(106, "OCT "+Str(octava1)+ " " + NotasEscala (cifrada1) + " - OCT " + str(octava2) +" "+ NotasEscala (cifrada2) + " " + intervalousado)
               EndIf
               If cntgap=12 Then cntgap=99 EndIf
               tiempo1=Timer

               Case 90 
           
           if candado=0 Then
              If cntgap=99 Then cntgap=12 EndIf
              SetGadgetText(90, "REPETIR EL ULTIMO " +Str (cntgap))
              If cntgap >0 Then
                TocarIntervalo (vec_inter(cntgap, 1),vec_inter(cntgap, 2))
              EndIf
              candado=1
              tiempo1=Timer
              If cntgap=12 Then cntgap=99 EndIf
           EndIf   

               Case 91 To 102
        Dim As Integer cualtoca=EventNumber-90
        If  candado=0 And vec_inter(cualtoca, 1) > 0 Then
        
        TocarIntervalo (vec_inter(cualtoca, 1),vec_inter(cualtoca, 2))
        Dim As Integer notabasex,intervalox
        notabasex=vec_inter(cualtoca, 1)
        intervalox=vec_inter(cualtoca, 2) -vec_inter(cualtoca, 1) +1

        octava1 = Int (notabasex/12) -1 
        cifrada1= (notabasex/12 - Int (notabasex/12) )*12 +1
        octava2 = Int ((notabasex+intervalox-1)/12) -1 
        cifrada2= ((notabasex+intervalox-1)/12 - Int ((notabasex+intervalox-1)/12) )*12 +1

        SetGadgetText(103, "Nro Teclas "+ Str(notabaseX)+ " " +Str (vec_inter(cualtoca, 2))  )
        SetGadgetText(104, "Salto Semitonos = " + Str (intervalox-1) )
        SetGadgetText(106, "OCT "+Str(octava1)+ " " + NotasEscala (cifrada1) + " - OCT " + str(octava2) +" "+ NotasEscala (cifrada2) + " " + intusado(intervalox))



          candado=1
          tiempo1=Timer
        EndIf     
       End Select
     EndIf  
         
             
Loop   

End Sub
'---------------------------------------------
Sub CTRL1240( )
'''FALTA PROCESAR L ACADENA DE FIGURAS HACER UN LOOP EN LACADENA
''Y TOCAR CON NOTEON NOTEOFF UNA CNOTA CUALQUIERA UN C o A
'' con las duraicones de la cadena y hacer silencio cuando sea
'' usar duracion y listo!!! 
Dim cadenafiguras As String
     
     MESSAGEBOX (hWndC, "ENTRE UNA CADENA I,P,I,F,I_L,SI, ETC EN UN ARCHIVO NUEVO O EXISTENTE DE CUALQUIER LONGITUD EL 1,2,3 INDICARA SONIDO EL 0 SIN SONIDO","CARGA DE FIGURAS O,P,I,L,F,E,X,H o I_L,P_I UNIDAS O SILENCIOS SI,SP.SI_SL ETC  ",MB_OK)
     Dim As String Ejercicio= OpenFileRequester("CREAR O CARGAR ARCHIVO CON UNA CADENA LUEGO GRABELA",ROLLDIR,"Texto (*.txt )"+Chr(0)+"*.txt"+Chr(0), OFN_CREATEPROMPT)
     Sleep 500
     Dim As Integer fi = FreeFile
     ''''Dim As String cadenapulsos
     ''If Ejercicio > "" Then
                    
          ''result=shell  ("notepad.exe "+ ejercicio) 'interrumpe la ejecucion espera que termine
          ' espera la entrada del usuario ,,,es inevitable muestre la consola por ahora
      threadwin=THREADCALL execwin (Ejercicio) 
  ThreadWait threadwin

Print #1,"ARCHIVO ";Ejercicio
ParenthWnd =0 ''ES UN HWND
'' compruebo si el notepad se cerro  o no asi espero al usuario jeje
'' y depaso sostengo al mismo al top obligando a que escriba algo o cierre
 Do  
   ParenthWnd = FindWindow("Notepad",null) 
 ''Print #1,"ParenthWnd  ...";ParenthWnd 
   SetForegroundWindow(ParenthWnd)
   If ParenthWnd = 0 Then
      Exit Do
   EndIf 
   Sleep 1000
 Loop     


     
''06-07-2026 SI ES ARCHIVO NUEVO TAMBIEN FUNCIONA SIN CERRAR EL PROGRAMA     

Do                
     If Open ( ejercicio For Input As FI ) =0 Then
Print #1,"ABRE HABER SI  HAY ALGO  "; ejercicio
          If Lof(FI) > 0 Then ' SI GRABO ALGO
Print #1,"LEE  "; ejercicio
               Input #fi, cadenafiguras
               Close FI
         If  cadenafiguras > "" Then
            Print #1, "3-cadenafiguras "; cadenafiguras
            Exit DO
         EndIf 
      Else
         Close FI
         Sleep 1000  
          End If
  Else
     ''NO PASA NADA
  EndIf
  Sleep 4000
Loop
      
     
End Sub

'-----------------------------------------------
Sub CTRL2500()
     ' abrir un midi-in ...con callback para Roll
     ' usamos los ports con SelPort los de Roll
     ' SINO SE SELECCIONO PORTIN Y PORTOUT EN EL MENU EJECUCIONES NO SE DEBE EJECUTAR ESTA RUTINA
     ' SI NO SE SELECIONO NADA TOMARA VALORES CERO PARA PORTIN Y PORTOUT
     ' ............................................................
     ' para cambiar al nuevo metodo de pista selecionada,esto deberia tener pistas con nombre
     ' para poder seleccionarlas por ahora no se cambia,,porque si tengo una camcion cargada
     ' habra nombres de pistas, pero si no tengo cancion cargada no habara nombres
     ' solucion si hay cancion seleccionar la pista de la cancion a usar, si no lo hay
     ' crear una fictica!!! 11 dic 24 IMPLEMETARLA!!!!
     
     Dim As UByte portin2500, portout2500
     For  i As Short =1 To 32
          If  CheckBox_GetCheck( cbxnum(i))= 1  Then
               portin2500  = pmTk(i).portin ' PREVIAMENTE SELECCIONADO
               portout2500 = pmTk(i).portout ' PREVIAMENTE SELECCIONADO
               ntk=i   ' ver esto
               portsal=portout2500
               
               ChangeProgram ( pmTk(i).patch  , pmTk(i).canalsalida, portout2500)
               Exit For  ' termina con el 1er seleccionado solo se toma 1 sola accion
          End If
     Next i
     Print #1,"listinAbierto( portin2500) ",listinAbierto( portin2500)
     Print #1,"listInCreado(portin2500) ",listInCreado(portin2500)
     If  listinAbierto( portin2500) = 0 Then
          If listInCreado(portin2500)  = 0 Then
               midiin(portin2500) = rtmidi_in_create_default()
               listInCreado(portin2500)  =1
          End If
          Print #1,"abriendo portin y call back",*nombrein( portin2500 )
          open_port (midiin(portin2500 ), portin2500, *nombrein( portin2500 ) )
          set_callback midiin(portin2500 ), @RollCallback, pp
          ' por ahrao iognoramos otros tipsod de mensaje los sysex!!
          ''     rtmidi_in_ignore_types  (midiin(portin2500 ), 1, 2, 4)
          teclado=1
          listinAbierto( portin2500) = 1
          jgrb=0
     End If
     HabilitarMIDIINROLL = HabilitarMIDIINROLL + 1
     If HabilitarMIDIINROLL=3 THEN ' tengo seleccionado portin para ROLL
          Print #1,"PORT IN ABIERTO PARA ROLL"
     End If
     
End Sub

Sub CTRL2502(hmessages As hmenu) ' PORTIN ROLL
     '25020 seleccionar midiin PORTIN ROLL
     Dim As Integer miport =2
     If PISTASROLLSELECCIONADA=0 Then
          Exit Sub
     End If
     
     ntk=GetItemListBox(PISTASROLL) +1 ' DEVUELVE A PARTIR DE CERO
     Print #1,"2502 NTK "; ntk
     If ntk=0 Then
          Exit Sub
     End If
     
     Print #1, "1] case 2502 portin, ntk  ", portin, ntk
     ' selportejec con opcoin 2 selecciona los port de entrada con 1 salida
     selport (miport )
     ' en esa rutina se ajusta la global npi nuemro  de puerto entrada
     Print #1, "2] case 2502portin, ntk  ", portin, ntk
     
     ' control de portin ,si hay un track de roll seleccionado le asignamos este portin entrado
     ' podemos asignar muchos a la vez , eliminamos estemetodo reemplaaremos por seleccion multiple
     '          For i As Short =1 To 32
     '             If CheckBox_GetCheck( cbxnum(i))= 1  Then
     pmTk(ntk).portin=CUByte(portin) ' evitamos el cero
     '
     '                 Exit For
     '             EndIf
     '          Next i
     
     
     HabilitarMIDIINROLL = HabilitarMIDIINROLL + 1
     If HabilitarMIDIINROLL=2 Then
          ' habilito abrir portin 2500
          HabilitarMIDIINROLL = 0
          SetStateMenu(hmessages,2500,0)
          SetStateMenu(hmessages,2501,0)
          
     End If
     
     
End Sub

Sub CTRL2504() 'Seleccionar midi-out roll
     '25020 seleccionar  PORTout ROLL
     Dim As Integer miport =1
     If PISTASROLLSELECCIONADA=0 Then
          Exit Sub
     End If
     
     ntk=GetItemListBox(PISTASROLL) +1 ' DEVUELVE A PARTIR DE CERO
     If ntk=0 Then
          Exit Sub
     End If
     
     
     Print #1, "1] case 2504 portout, ntk  ", portout, ntk
     ' selportejec con opcoin 2 selecciona los port de entrada con 1 salida
     selport (miport )
     ' en esa rutina se ajusta la global npi nuemro  de puerto entrada
     Print #1, "2] case 2504 portout ntk  ", portout, ntk
     
     ' control de portin ,si hay un track de roll seleccionado le asignamos este portin entrado
     ' podemos asignar muchos a la vez
     '          For i As Short =1 To 32
     '             If CheckBox_GetCheck( cbxnum(i))= 1  Then
     '                 pmTk(i).portout=CUByte(portout) ' evitamos el cero
     '
     '                 Exit For
     '             EndIf
     '          Next i
     
     
     HabilitarMIDIINROLL = HabilitarMIDIINROLL + 1
     If HabilitarMIDIINROLL=2 Then
          ' habilito abrir portin 2500
          HabilitarMIDIINROLL = 0
          SetStateMenu(hmessages,2500,0)
          SetStateMenu(hmessages,2501,0)
          
     End If
     
End Sub
'-------------------------------------------------
Sub CTRL2505 () 'Abrir      Puertos MIDI-OUT roll
     '------------ABRIR PORT DE SALIDA ---<<<<< ROLL de la lista
     Print #1,"abriendo port....si no se selecciona previamnete toma cero"
     Dim As Integer k1,k2,resultado
     If PISTASROLLSELECCIONADA=0 Then
          Exit Sub
     End If
     
     k2=GetItemListBox(PISTASROLL) +1 ' DEVUELVE A PARTIR DE CERO
     If ntk=0 Then
          Exit Sub
     End If
     
     k1=CInt(pmTk(k2).portout)
     Print #1,"midiout ",k1, *nombreOut(k1)
     resultado=CheckPortout(k1)
     If resultado=0 Then
          Print #1,"Port usando en Play teclado ",portout
          Print #1,"-------------------------------------"
          HabilitarMIDIINROLL = HabilitarMIDIINROLL + 1 ' ACA DEBERIA SER 4
          'LAS 2 SELECCIONES IN OUT Y LAS 2 APERTURAS IN OUT
     Else
          Print #1,"NO SE ABRE NINGUN PORT",*nombreOut(k1)
     End If
     
End Sub
'-----------------------------------------
Sub CTRL2506() 'Cerrar    Puertos MIDI-OUT de roll
     Dim k1 As Integer
     
     For  i As Short =1 To 32
          If  titulosTk(i) > "" Then
               k1=pmTk(i).portout
               Print #1,"midiout ",k1, *nombreOut(k1)
               alloff( pmTk(i).canalsalida,k1 )
               listoutAbierto(k1)=0
               close_port midiout(k1)
          End If
     Next i
     
     
End Sub



'' ///////////////////// GADGET //////////////////////////

Sub ReordenarContenidoEjecs (nroPista As integer)
   Dim as Integer i1,k1,pis
Dim As ejecparam    vacio1''se supone vacio
Dim As ejecparam2  vacio2' vacio
Dim As rangoOct    vacio3
Dim As vivo  vaciovivo
 
    ''' For i1=1 To tocatope 
      '''    If i1 = nroPista Then 'LA Q SE BORRO
               Print #1," neoPista, tocatope,tocaparam(nroPista).nombre "; nroPista,tocatope,tocaparam(nroPista).nombre
               For k1= nroPista+1 To tocatope ' en los vectores no en pantalla
                Print #1,"k1, tocaparam(k1).nombre  ", k1, tocaparam(k1).nombre
                         If tocaparam(k1).MaxPos > 0 Then
                            Toca (k1-1) = Toca(k1)
                            tocaparam (k1-1) = tocaparam(k1)
                            tocaparam2 (k1-1) = tocaparam2(k1)
                            pmEj(k1-1) = pmEj(k1)

                   tocaparam(k1)= vacio1''se supone vacio
                   tocaparam2(k1)=vacio2' vacio
                   pmEj(k1)= vacio3
                  Toca(k1)=vaciovivo

                         EndIf
                         ''''tocaparam(k1-1).orden = CUByte(k1-1)
                         ''''tocaparam (k1) = Tocaparborra ' BORRADO DE TOCAPARAM(K1)
                        '''' nombrepis=tocaparam(k1-1).nombre
                    ''End If
               Next k1
               tocatope=tocatope -1
              ntkp=ntkp -1
              TopeEjec=TopeEjec-1
               Print #1,"tocatope ", tocatope
              
      '''    End If
    ''' Next i1


End Sub

Sub comprimirListaEjecs(nroPista As integer)
     ' lalista comprime perse solo falta rebombrar
     ' sitengo 1,2,3 y borro 2 (nroPista) queda 1,3 ordenadas y apiladas contiguas autoamticamemte
     ' por el gadget sin hacer nada. Debo copiar el contenido de 3 en la 2 ya que si selecciono 3
    ' que quedo en blanco se escucha 
     
     Dim as Integer i1,k1,pis
     Dim As String nombrepis
     Dim Tocaborra  as vivo 'datos
     Dim tocaparborra  As ejecparam ' TODO EN CERO USAMOS PARA BORRAR, parametros
     
     
     For i1=1 To 32
          If i1 = nroPista Then 'LA Q SE BORRO
               Print #1," i1, tocatope,tocaparam(i1).nombre "; i1,tocatope,tocaparam(i1).nombre
               
               For k1= nroPista+1 To tocatope ' en los vectores no en pantalla
                    ''''If tocaparam(k1).nombre >"" Then
                         Print #1,"tocaparam(k1).nombre ,k1 ", tocaparam(k1).nombre, k1
                         If tocaparam(k1).MaxPos > 0 Then
                            Toca (k1-1) = Toca(k1)
                            tocaparam (k1-1) = tocaparam(k1)
                            tocaparam2 (k1-1) = tocaparam2(k1)
                         EndIf
                         ''''tocaparam(k1-1).orden = CUByte(k1-1)
                         ''''tocaparam (k1) = Tocaparborra ' BORRADO DE TOCAPARAM(K1)
                        '''' nombrepis=tocaparam(k1-1).nombre
                    ''End If
               Next k1
               tocatope=tocatope -1
               Print #1,"tocatope ", tocatope
               Exit For
          End If
     Next i1
     
   ''''Toca (k1) = Tocaborra
     
     
     
     For pis = 1 To tocatope
          ReDim  toc.trk(1 To tocaparam(pis).maxpos)
          
          Print #1,"----------datos almacenados en toc()-------------pista midiin----> ",pis
          Print #1,"tocaparam(pis).maxpos),ntoca ",tocaparam(pis).maxpos, pis
          
          For j As Integer =1 To   tocaparam(pis).maxpos
               toc.trk(j).modo=Toca(pis).trk(j).modo
               toc.trk(j).nota=Toca(pis).trk(j).nota
               toc.trk(j).vel=Toca(pis).trk(j).vel
               '        Print #1, toc(j).modo;" ";toc(j).nota;" ";toc(j).vel
          Next j
          Dim tocap As ejecparam = tocaparam(pis)
          
          Print #1,"comprimir PARAMETROS EJEC nombre ",pgmidi.tocap.nombre
          Print #1,"PARAMETROS EJEC mapos ",pgmidi.tocap.maxpos
          Print #1,"PARAMETROS EJEC orden ",pgmidi.tocap.orden
          Print #1,"PARAMETROS EJEC delta ",pgmidi.tocap.delta
          Print #1,"PARAMETROS EJEC portout ",pgmidi.tocap.portout
          Print #1,"PARAMETROS EJEC patch ",pgmidi.tocap.patch
          Print #1,"PARAMETROS EJEC canal ",pgmidi.tocap.canal
          ntkp=pis
          
          ' aca es diferente elchequeo me da el nro de la pista, en estecaso =eje
          pgmidi.toc=toc
          'pgmidi.tocatope = tocatope
          pgmidi.tocap = tocap
          'threadGrabamidi=@pgmidi
          
          grabariniciotxt (NombreCancion, EJECUCION)
          GrabarMidiIn(pgmidi,pis)  ' POR 1015 comprimir listas
          
          
     Next pis
     Dim comando As String
     comando="del " + DirEjecSinBarra + "\"+tocaparam(ntoca).nombre
     Print #1,"comando borrar archivo ";comando
     Shell comando
     Sleep 100
     
     ' cargar de nuevo
     Dim As Integer barra = InStrRev(tocaparam(ntoca).nombre,"\")
     Dim  lugar As String
     lugar=DirEjecSinBarra 'Mid(tocaparam(ntoca).nombre, 1, barra-1)
     Print #1,"path de carpeta ejec  ", lugar
     
     CTRL1016 (lugar)
     
End Sub

Function bmp_load( ByRef filename As Const String ) As Any Ptr
     
     Dim As Long filenum, bmpwidth, bmpheight
     Dim As Any Ptr img
     
     '' open BMP file
     filenum = FreeFile()
     If Open( filename For Binary Access Read As #filenum ) <> 0 Then Return NULL
     
     '' retrieve BMP dimensions
     Get #filenum, 19, bmpwidth
     Get #filenum, 23, bmpheight
     
     Close #filenum
     
     '' create image with BMP dimensions
     img = ImageCreate( bmpwidth, Abs(bmpheight) )
     
     If img = NULL Then Return NULL
     
     '' load BMP file into image buffer
     If BLoad( filename, img ) <> 0 Then ImageDestroy( img ): Return NULL
     
     Return img
     
End Function

Sub ejecutarComando (comando As String)
     Print #1, "TEXTO ENTRADO POR LINEA DE COMANDOS "; comando
     comando=UCase(Trim(comando))
     
     If  InStr(comando,"AJUS") > 0 Or InStr(comando,"AJUST") > 0 Or InStr(comando,"AJUSTAR")> 0 Then
          Print #1, "QUIERE AJUSTAR "; comando
          
     End If
     
End Sub
'---------------
Sub ReproducirTodasLaSPistas()
     ' NO SE PUEDE LLAMAR DESDE SC_SPACE, LA BARRA DE ESPACIO CANCELA AL REPRODUCIR EJECS,
     ' DE MODO QUE QUEDA CODIGO DUPLICADO, YA NO ME DA GANAS DE SABER PORQUE MIERDA..
     ' LOS CODIGOS DUPLICADOS EN ESTE PROGRAMA SUELEN SER NECESARIO SINO CANCELA, CANCELA
     ' Y CANCELA,JEJE
     ''AGREGARLE LOS SOLOS!!!
     If (playb = NO Or Cplay=NO )And (MaxPos> 2  Or Maxgrb > 2) Then ' 23-02-22 ningun play
          '''If playb = NO And play=NO And Cplay=NO And MaxPos > 1 Then ' 23-02-22 ningun play
          
          '''  Print #1,"ENTRA POR COMEDIT<>LECTURA ???"
          GrabarPenta=0
          naco=0:naco2=0
          '' Print #1,"====> INSTANCIA ";INSTANCIA
          If INSTANCIA = ARG7_NOMBRECANCION Or instancia= ARG107_FICTICIO Or instancia <= ARG4_INSTRU  Then '04-10-2025
          Else
               ' SetGadgetstate(BTN_ROLL_GRABAR_MIDI,0) ' 10-04-2022 DE  VENTANA CTROL
               SetGadgetstate(15,0) ' 20-02-2025
          End If
          '   print #1,"SPACE call play"
          'Print #1,"CANCIONCARGADA = TRUE And Cplay=NO  ",CANCIONCARGADA, Cplay
          If CANCIONCARGADA = TRUE  And CPlay=NO   Then
               'Print #1,"ENTRO POR PULSO ESPACIO PLAYCANCION",Cplay
               Print #1,"USANDO PLAYCANCION"
               Parar_De_Dibujar=NO
               Cplay=SI : s5=NO 'Necesita mas tiempo de cpu
               '      Sleep 100
               thread1 = ThreadCall  PlayCancion(Track())
               grabariniciotxt(NombreCancion, CANCION)
               FileFlush (-1)
               
          ElseIf   playb=NO And  CANCIONCARGADA = FALSE Then
               Print #1,"llama a playall"
               Playb=SI:s5=NO
               '       Sleep 100
               thread2 = ThreadCall  playAll(Roll)
          End If
          If maxgrb > 0 And playEj=NO Then
               playEj=SI
               Print #1,"ENTRO POR PULSO ESPACIO PLAYEJ PLAYTOCAALL"
               threadG = ThreadCall  PlayTocaAll(ptoca)
          End If
          menunew=MENU_INICIAL
          cierroedit= 0
     End If
     
     ' test de todo
     
End Sub
'-------------------
Sub PutByte(f As Integer, valor As UByte)
     Put #f, , valor
End Sub
' Imita write_int32
Sub WriteInt32(f As Integer, val_ As UInteger) ' Cambiado val por val_
     PutByte(f, (val_ Shr 24) And &HFF)
     PutByte(f, (val_ Shr 16) And &HFF)
     PutByte(f, (val_ Shr 8)  And &HFF)
     PutByte(f,  val_         And &HFF)
End Sub
' Imita write_int16
Sub WriteInt16(f As Integer, val_ As UShort) ' Cambiado val por val_ writeBigEndianUShort
     '' es un writeBigEndianUShort
     PutByte(f, (val_ Shr 8) And &HFF)
     PutByte(f,  val_       And &HFF)
End Sub

' Imita write_vlq
Sub WriteVLQ(f As Integer, val_ As UInteger) ' Cambiado val por val_
     ''**Variable Length Quantities (VLQ)**. - Crucial for MIDI Delta Times
     Dim buffer(0 To 3) As UByte
     Dim count As Integer = 0
     Dim  As UByte   b=0
     Dim  As Integer i=0
     
     If val_ = 0 Then
          PutByte(f, 0)
          Exit Sub
     End If
     
     ' Extraer grupos de 7 bits
     While val_ > 0
          ''     Print #1,"val _ "; val_
          b = val_ And &H7F
          val_ = val_ Shr 7
          ''      Print #1,"count , b "; count, b
          buffer(count) = b
          count += 1
     Wend
     
     ' Escribir en orden inverso
     For i = count - 1 To 0 Step -1
          If i > 0 Then
               PutByte(f, buffer(i) Or &H80)
          Else
               PutByte(f, buffer(i))
          End If
     Next
End Sub
' otra referencia
'http://www.petesqbsite.com/sections/express/issue18/midifilespart1.html
'------------------------------------------------------------------------
'---------- get info about MIDI event ----------
'
Function getMidiInfo(thisEvent As tEvent Ptr, showMidiFormat As Integer) As String
     Dim As String r,s
     If thisEvent->pNext<>0 Then
          s=wmidi.getEvPara(thisEvent)
          If showMidiFormat=1 Then
               r=" Ticks:"+wmidi.intLeft(thisEvent->evTicks,6)_
               +" "+wmidi.eventInfo(thisEvent->evCode).paraName+" "+s
          ElseIf showMidiFormat=2 Then
               r=" @:"+Hex(thisEvent->evAddr,6)_
               +" Tk:"+wmidi.intLeft(thisEvent->evTicks,7)_
               +" qN:"+wmidi.intLeft(Int(10*thisEvent->evTicks/wmidi.globalDivision)/10,6)_
               +" Code:"+Hex(thisEvent->evCode,4)_
               +" Para:"+s _
               +" ("+wmidi.eventInfo(thisEvent->evCode).paraName+")"
          End If
     End If
     Return r
End Function
'---------------------------
Sub CargarMidi()  ' cargar a Roll o directo a rtk o ejec
     ' rtk seria lo mas facil creo
     ' por ahora si tengo un midi de varis pistas, lo cargo en Reaper
     ' y grabo una sola pista a *.mid luego lo levanto en rollmusic
     ' y la grabo a rtk..Otra forma seria ver si puedo grabar desde Reaper pista a pista
     ' con un cable o conexion de LoopMidi a Rollmusic ejecutar la pista en Reaper
     ' con salida a LoopMidi. Esa ultima la tomo como entrada en rollmusic
     '' y la grabo como ejecucion.
     '' asi podria pasar pista a pista todo a ejec y de ahi con un solo comando
     '' lo pasaria a cancion,,!! Trabajoso por eso debo tratar de leer directo de disco
     '' usamos rutina de fmidi.bi
     Dim nombrea As String
     nombrea = OpenFileRequester("","","Midi files (*.mid)"+Chr(0) , OFN_CREATEPROMPT)
     
     wmidi.loadFile(nombrea)
     
     If wmidi.readMidi()>1 Then
          Print #1,
          Print #1,"========================================="
          Print #1," MIDI File Info"
          Print #1,"========================================="
          Print #1,
          Print #1,
          Print #1,"MIDI File        = "+nombrea
          Print #1,"MIDI Format Type = "+Str(wmidi.globalFormatType)
          Print #1,"Number Of Tracks = "+Str(wmidi.globalNumOfTracks)
          Print #1,"Time Division    = "+Str(wmidi.globalDivision)+" Ticks per Beat"
          Print #1,
          Print #1,
          Print #1,"========================================="
          Print #1," MIDI Events"
          Print #1,"========================================="
          Print #1,
          For t As Integer=1 To wmidi.trackPtr-1
               Print #1,
               Print #1,"Track "+Str(t)
               wmidi.thisEvent=wmidi.track(t)
               While wmidi.thisEvent->pNext<>0
                    wmidi.thisEvent = wmidi.thisEvent->pNext
                    Print #1, getMidiInfo(wmidi.thisEvent,wmidi.globalFormatType) '''' 2)
               Wend
               Print #1,
          Next t
          
     End If
     ''------------------------------------------------------------
     '''''CARGAR A RTK
     
     
     
     
     '
End Sub
'------------------------------------------------------------------------
Sub GrabarRollAmidiTipo0()
     ' EL PATCH NO QUEDA BIEN ....
     ' 1 ) ES LA QUE MAS ME INTERESA Graba solo un Track
     ' TERMINADO completo basico volumen, patch, eco , coro,tempo, time signature, PPQN
     ' --- PROGRAMA PRINCIPAL ---
     ' A) PRUEBA DE FUNCIONAMIENTO EN EL MENU DE ROLL
     ' funciona para una sola pista siempre con instrumento piano como version de prueba
     ' MIDI TIPO 0 , NO TIENE EFECTOS NI INSTRUMENTO NI NADA 1ERA VERSION
     Dim f As Integer
     f = FreeFile()
     '1) grabamos la pista de Roll presente en Roll Grafico. haremos otra para cuando esta
     ' en la lista de cancion.-
     '1.1) determinar el nombre del roll suele estar en variable nombre o en titulosTk(ntk)
     
     If nombre = "" Or titulosTk(ntk) ="" Then
          Exit Sub
          ' avisar del error
     End If
     ' nombre tiene el path y extension .roll cambiamoa a .mid
     Dim As String nombremidi = UCase(nombre)
     Dim As Integer kp, kp2
     kp = InStrRev (nombremidi,".ROLL")
     kp2 = InStrRev (nombremidi,".RTK")
     If kp =0 And kp2 > 0 Then
          kp=kp2
     End If
     nombremidi=Mid (nombremidi , 1,kp-1) +".MID"
     
     Dim temp_byte As UByte
     Print #1,"NOMBREMIDI ", nombremidi
     Open  nombremidi For Binary As #f
     Seek f, 1  'veremos si sobreescribe hasta ahora no sobreescriba el hdp
     'If f = 0 Then
     '    Print #1,"Error abriendo archivo ",nombremidi
     '    End
     'End If
     
     ' --- 1. HEADER CHUNK --- 0x4d546864  4 bytes M T H D
     PutByte(f, 77) ' M 4d
     PutByte(f, 84) ' T 54
     PutByte(f, 104)' h 68
     PutByte(f, 100)' d 64
     
     WriteInt32(f, 6)       '// 4 bytes 32 bit, [00|00|00|06]Header Length siempre 6 dice que siguen tres campos de 2 bytes
     WriteInt16(f, 0)       '// 2 bytes, [00|00]Format 0 ,,, o [00|01]Formato 1 (Corregido WriteInt16 vs Int32 en la version anterior)
     WriteInt16(f, 1)       '// 2 bytes, 16 bit ,nro tracks [00|01] 1 track
     Dim PQ As UShort=CUShort(PPQN)
     WriteInt16(f, PQ)     '// 2 bytes, 16 bit,Time Division  pulsos por negra (PPQN) Pulse Per Quearter Note
     
     '--- FIN CHUNK HEADER MHTD
     '***********************************************
     ''120 PPQN is a common value wikipedia
     ' 128 me pareceria mejor que 96 ,,480 es demasiado...lo dejamos en 96 por ahora
     'bit 15 | bits 14 thru 8                |  bits 7 thru 0  <=== los 16 bits o 2 bytes
     '0        | ticks per quarter-note (96) |
     '1        | negative SMPTE format           |ticks per frame
     'https://midimusic.github.io/tech/midispec.html
     'All MIDI Files should specify tempo and time signature. If they don't, the time signature
     'is assumed to be 4/4, and the tempo 120 beats per minute.
     'https://musicareas.com/software/midi1.php
     '- Todo lenguaje de programación requiere de sus comandos (instrucciones) y de datos asociados a los mismos. Los MIDI-Bytes pueden ser de dos tipos:
     '    Byte de Estado              1xxx xxxx (Instrucción)
     '    Byte de Información     0xxx xxxx (Dato)
     ' el bit mas significativo 'MSB' (el de más a la izquierda), fija la diferencia entre ambos
     '- Como quedan siete bits disponibles, se deduce que con ellos se pueden asignar hasta 128 valores diferentes: 0 a 127 (número mágico en MIDI).
     '  Desde: 000 0000 = 0  (00h), hasta: 111 111 = 127 (7Fh)
     '-> Un Byte de Estado, acompañado de su/s correspondiente/s Byte/s de Información forman un Mensaje MIDI.
     ' Podemos distinguir 3 tipos de Mensajes:
     '   Mensajes de Canal -> Mensajes de Voz, Mensajes de Modo
     '   Mensajes de Sistema -> Sistema Común,Sistema de Tiempo Real
     '   Mensajes Auxiliares -> Sistema Exclusivo (SysEx),Otros
     ' --- 2. TRACK CHUNK ---
     Dim track_start_pos As Long
     Dim len_pos As Long
     '' EL TRACK NUMERO UNO Y UNICO CON TODO PARAMETROS Y NOTAS
     track_start_pos = Loc(f)
     PutByte(f, 77) 'M
     PutByte(f, 84) 'T
     PutByte(f, 114) 'r
     PutByte(f, 107) 'k
     
     ' primer track puede tener o no notas musicales EN EL MIDI  TIPO 1 PERO ESTE ESE EL TIPO 0
     
     fileFlush(-1)
     len_pos = Loc(f) +1  ''mi modi 'posicion 1 de los 4 bytes que siguen donde dira la longitud de los datos
     
     WriteInt32(f, 0) ' Placeholder  ACA ESCRIBE LA LONGITUD
     
     '------------------------------0000000000----------------------------
     ' FF 01 len text Text Event puede ir el nombre del track nombremidi ok
     Dim As Integer lenmidi , ic,ilb
     Dim As String nombresinpath
     ilb=InStrRev(nombremidi,"\")
     nombresinpath=Mid(nombremidi,ilb+1)
     lenmidi=Len(nombresinpath)
     WriteVLQ(f, 0)
     temp_byte = &HFF: PutByte(f, temp_byte)
     temp_byte = &H03: PutByte(f, temp_byte)
     temp_byte = lenmidi: PutByte(f, temp_byte)
     For ic=1 To lenmidi
          temp_byte = Asc(Mid(nombresinpath,ic,1)) : PutByte(f, temp_byte)
     Next ic
     ' ----------PATCH INSTRUMENTO en archivo *.mid se ve bien C145 para oboe pero no lo lee el reproductor
     WriteVLQ(f, 0)
     
     ' pmTk(0).patch tiene la ultima seleccion aunqeu no se grabe debe andar
     '' pmTk(0).canalsalida = 9 Then ' es el 10 de precusion 10
     ''temp_byte = &HC9: PutByte(f, temp_byte)
     '' hc0=144 como el note on  ,, quedando para todo canal del 0 al 15
     ''ESTAMANDANDO TODO A CANAL 1 !!
     ' El banco de percusión estándar es el Programa 0
     temp_byte = &HC0 + pmTk(ntk).canalsalida: PutByte(f, temp_byte)
     Print #1,"Program change y canal ";temp_byte
     If pmTk(ntk).canalsalida=9 Then
          temp_byte = 0: PutByte(f, temp_byte)
          Print #1,"Patch percucion ";temp_byte
     Else
          temp_byte = pmTk(ntk).patch: PutByte(f, temp_byte)
          Print #1,"Patch  normal ";temp_byte
          
     End If
     ''Print #1, "midi grabacion pmTk(0).patch ",pmTk(0).patch
     ''Print #1, "nombre instrumento  PERCUSION"
     
     ''Print #1, "midi grabacion pmTk(0).patch ",pmTk(0).patch
     ''Print #1, "nombre instrumento " ,  NombreInst(pmTk(0).patch)
     
     ''EndIf
     ' 0XB1 0X07 0X64 = CAMBIO DE CONTROL EN CANAL 1 VOLUMEN 100
     '------------------------------------------------------
     ' el portout nunca se graba en los archivos midi, pero proque
     ''si se graba con un portout no anda con otro??
     '--------------------------------------------------------
     '   Paneo (pmTk(0).pan, pmTk(0).canalsalida,pmTk(0).portout)  modo B0 para canal 0, paneo=10
     WriteVLQ(f, 0)
     temp_byte = &HB0+pmTk(ntk).canalsalida: PutByte(f, temp_byte)
     temp_byte = 10 :  PutByte(f, temp_byte)
     temp_byte = pmTk(ntk).pan: PutByte(f, temp_byte)
     '---------------------------------------------------------
     '   Eco   (pmTk(0).eco,  pmTk(0).canalsalida,pmTk(0).portout) B0 , 91
     WriteVLQ(f, 0)
     temp_byte = &HB0+pmTk(ntk).canalsalida: PutByte(f, temp_byte)
     temp_byte = 91 :  PutByte(f, temp_byte)
     temp_byte = pmTk(ntk).eco: PutByte(f, temp_byte)
     '-------------------------------------------------------
     '   Chorus(pmTk(0).coro,  pmTk(0).canalsalida,pmTk(0).portout)
     WriteVLQ(f, 0)
     temp_byte = &HB0+pmTk(ntk).canalsalida: PutByte(f, temp_byte)
     temp_byte = 93 :  PutByte(f, temp_byte)
     temp_byte = pmTk(ntk).Coro: PutByte(f, temp_byte)
     '-----------------------------------------------------
     ' VOLUMEN Roll
     WriteVLQ(f, 0)
     temp_byte = &HB0 + pmTk(ntk).canalsalida: PutByte(f, temp_byte)  '''B0 O B1 SEGUN AUTOR CAMBIAN?
     temp_byte = 7 :  PutByte(f, temp_byte)
     temp_byte = pmTk(ntk).vol: PutByte(f, temp_byte)
     
     '---------------------------------------------
     ''FF 20 01 cc MIDI Channel Prefix, The MIDI channel (0-15) CANAL SALIDA GENERAL
     ' FLATARIA PONERLO EN CADA NOTA COMO ANTES ? SI...
     ''- FF 20 01 cc MIDI Channel Prefix
     '' The MIDI channel (0-15) contained in this event may be used to associate a MIDI channel
     '' with all events which follow, including System exclusive and meta-events.
     '' => This channel is "effective" until the next normal MIDI event (which contains a channel) or
     '' the next MIDI Channel Prefix meta-event. If MIDI channels refer to "tracks", this message
     '' may be put into a format 0 file, keeping their non-MIDI data associated with a track.
     '' This capability is also present in Yamaha's ESEQ file format.
     WriteVLQ(f, 0)
     temp_byte = &HFF: PutByte(f, temp_byte)
     temp_byte = &H20: PutByte(f, temp_byte)
     temp_byte = &H01: PutByte(f, temp_byte)
     temp_byte = pmTk(ntk).canalsalida+1: PutByte(f, temp_byte)
     Print #1,"CANALSALIDA GRABADO A MIDI ",temp_byte
     '------------------------------------------------------------
     'FF 58 04 nn dd cc bb Time Signature (nn numerador, dd denominador'
     ' dd en potencia de 2, 2 es 2^2=4 ->denominador 4, 4/4 es 04 02
     'FF 58 04 nn dd cc bb Time Signature  ' 255=ff,
     ' CALCULO DE nn y dd
     
     Dim As UByte nn, dd, cc, bb
     nn=pmTk(ntk).tipocompas  ' las constantes Tcompas2_4 coinciden con el numedaor y es el tipocompas o ritmo
     Select Case nn
     Case 2, 3,4
          dd=2  ' 2^2 = 4
     Case 5 ,6, 7, 12
          dd=3 ' 2^3=8
     Case Else ''4/4
          nn=4
          dd=2
     End Select
     ' escribo el tempo  falta el cc y el bb ?? sale de Function tempoString ya lo tenia analizado
     Select Case nn
     Case 2,3,4
          cc=24
          bb=8
     Case 5,6,7,12
          cc=36
          bb=8
     Case Else
          cc=24
          bb=8
          
     End Select
     'Time Signature 2/4,3/4.4/4/, 6,8 etc
     WriteVLQ(f, 0)
     temp_byte = &HFF: PutByte(f, temp_byte)
     temp_byte = &H58: PutByte(f, temp_byte)
     temp_byte = &H4: PutByte(f, temp_byte)
     temp_byte = nn : PutByte(f, temp_byte)
     temp_byte = dd : PutByte(f, temp_byte)
     temp_byte = cc : PutByte(f, temp_byte)
     temp_byte = bb : PutByte(f, temp_byte)
     
     '--------------------------------------------------
     
     'falta varias cosas en el encabezado
     ' TEMPO
     MICROSEGUNDOS_POR_NEGRA = 60000000/tiempoPatron ' 60 MILL /BPM GLOBAL 1 MILLON USEG
     
     ' microsegundos por negra 0xFF 0x51 0x03 tt
     ' LOS DELTATIME SE ESCRIBEN EN TICKS para este metodo
     WriteVLQ(f, 0)
     temp_byte = &HFF: PutByte(f, temp_byte)
     temp_byte = &H51: PutByte(f, temp_byte)
     temp_byte = &H3: PutByte(f, temp_byte)
     Dim As String s=Hex(MICROSEGUNDOS_POR_NEGRA,6)
     Print #1,"MICROSEGUNDOS_POR_NEGRA ",s
     
     temp_byte =  VAL ("&H" + Mid(s,1,2)): PutByte(f, temp_byte)
     temp_byte =  VAL ("&H" + Mid(s,3,2)): PutByte(f, temp_byte)
     temp_byte =  VAL ("&H" + Mid(s,5,2)): PutByte(f, temp_byte)
     
     GrabaEventosMidiDirecto(f)
     
     ' End of Track
     WriteVLQ(f, 0)
     temp_byte = &HFF: PutByte(f, temp_byte)
     temp_byte = &H2F: PutByte(f, temp_byte)
     temp_byte = 0:    PutByte(f, temp_byte)
     
     ' --- 4. ACTUALIZAR LONGITUD (CORREGIDO) ---
     
     ' 1. Capturar posición ACTUAL (el final del archivo)
     Dim end_pos As Long = Loc(f) +1
     
     ' 2. Calcular longitud REAL
     ' La longitud es: (Posicion Final) - (Posicion Inicio Datos)
     ' Posicion Inicio Datos = len_pos + 4
     Dim data_len As UInteger = end_pos - (len_pos +4)
     
     ' 3. Retroceder al lugar donde escribir la longitud
     
     Seek #f, len_pos
     ' 4. Escribir la longitud correcta
     WriteInt32(f, data_len)
     
     Close #f
     
     'Print "MIDI generado : TEST_ROLL.mid"
     'Print "Longitud de datos del track: "; data_len; " bytes"
     'Print "Si el numero es positivo (ej. 132 o similar), el archivo esta bien."
     
     mensajeEstado="PISTA A MIDI TERMINADA."
     PlaySound(ROLLDIR+"recur\Ring05.wav", 0, SND_FILENAME+SND_NODEFAULT + SND_ASYNC )
     
     
End Sub
'--------
Sub GrabaEventosMidiDirecto (f As integer)
     ''https://www-weigu-lu.translate.goog/music/midi_files/index.html?_x_tr_sl=en&_x_tr_tl=es&_x_tr_hl=es&_x_tr_pto=sge#link_0
     /'
     El encabezado de un archivo MIDI, conocido como
     MThd (MIDI Track Header), contiene metadatos esenciales de 14 bytes totales (incluyendo la cabecera MThd de 4 bytes y longitud de 4 bytes) que definen la estructura del archivo. Sus campos principales son el tipo de formato, número de pistas y la resolución temporal, todos en formato Big Endian.
     Campos principales del Header MIDI (MThd):
     
     ID de Identificación (4 bytes): Siempre contiene la cadena ASCII MThd (
     ).
     Longitud del Encabezado (4 bytes): Indica el tamaño de los datos siguientes. Casi siempre es 6 bytes (
     ) para MIDI 1.0.
     Tipo de Formato (2 bytes):
     0: Una sola pista (toda la música en una pista).
     1: Múltiples pistas síncronas (más común).
     2: Múltiples pistas independientes.
     Número de Pistas (2 bytes): Indica la cantidad total de fragmentos de pista (MTrk) en el archivo.
     División / Resolución (2 bytes): Define la unidad de tiempo (ticks) por negra.
     Positivo: Indica divisiones por negra (ej. 480 ticks/negra).
     Negativo: Indica formatos SMPTE (tiempo absoluto).
     
     Todos los datos se almacenan en el orden MSB primero (Most Significant Byte first).
     '/
     'COPIAMOS PLAYALL Y ADAPTAMOS
     
     '<<< 30-03-2025 anda ok para roll desde ejec o Roll desde entrada manual >>>>
     ' en manual las velocidades son una sola semi fuerte, hasta que compas pueda
     
     Print #1,"' ----------------------------------------------------"
     Print #1,"'        GRABANDO EVENTOS MIDI DE PISTA ROLL EN EDITOR "
     Print #1,"'-----------------------------------------------------"
     
     ''  el vector es Roll
     
     Dim i As Integer
     Dim temp_byte As UByte
     
     '--------------------------------
     ntk=0
     On Local Error GoTo fail
     ReDim  NroEventoPista(1 ) As Integer
     NroEventoPista(1)=3 'play cancion empieza en 4
     Dim NroEvento As integer
     
     ' EL  ENCABEZADO SE ESCRIBE EN EL LLAMADOR ACA SOLO LOS TRACKS
     
     
     Dim As Integer i1
     Dim As UByte k1
     
     
     indEscala=1 ' inicializamos la guiade escalas a la 1era
     
     Dim As Integer i2,i3,i4,i5,jmidi,jmidiold=0,RepeIni,RepeFin,finalloop=0,comienzoloop=0
     Dim As Integer comienzo=1, final=pmTk(0).MaxPos,velpos =0,cntrepe,final2=0,comienzo2=0
     Dim As UByte canal=0,vel=90
     ' canal 0 es el 1 van d 0 a 15
     
     Dim As Double start
     Dim As Integer cpar=0,nj, durj,tiempoFiguraSig
     Dim As UByte dura=0,duraold=0
     Dim As Integer liga=0,notapiano=0,old_notapiano=0, iguales=0, distintos=0
     Dim leng As UInteger <8>
     Dim result As Integer
     
     ' pasarlos a eventos MIDI  estos efectos Y EL SETEO DE INSTRUMENTO GM
     '    Paneo (pmTk(0).pan, pmTk(0).canalsalida,pmTk(0).portout)
     '    Eco   (pmTk(0).eco,  pmTk(0).canalsalida,pmTk(0).portout)
     '    Chorus(pmTk(0).coro,  pmTk(0).canalsalida,pmTk(0).portout)
     '    ChangeProgram ( pmTk(0).patch, pmTk(0).canalsalida, pmTk(0).portout)
     patchsal =pmTk(0).patch
     
     
     jmidi=0
     ''comienzo=posicion
     comienzo=1
     final=pmTk(0).MaxPos
     finalloop=final
     
     If pasoZona1 > 0 Then
          comienzo=pasoZona1
          comienzoloop=comienzo
     End If
     
     If pasoZona2 > 0 Then
          final=pasoZona2
          finalloop=final
     End If
     
     
     Dim As float ajuste=1.0
     portsal=pmTk(0).portout  '''no vamos a cambiar en la secuencia el midiout ni canal o si??
     canal=pmTk(0).canalsalida
     Dim As UInteger  tickdif=0
     
     For jmidi=comienzo To final
          
          If pmTk(0).vol > 13 Then ' 10%
               ajuste = pmTk(0).vol/127
          End If
          ' o sea pmTk(0).vol es el ajuste se lo pasa como una fraccion del maximo rango 127
          If pmTk(0).ejec =1 Or Roll.trk(1,NA).onoff = 1 Then
               ' Print #1,"   UN ARCHIVO CON DATOS DE EJECUCION POR TECLADO CONVERTIDOS A ROLL"
          Else
               'Print #1,"ARCHIVO DATOS EDICION MANUAL "
               
               If Compas(jmidi).nro = -1 Then
                    velpos=vfuerte * ajuste
               End If
               If Compas(jmidi).nro = -2 Then
                    velpos=vdebil  * ajuste
               End If
               If Compas(jmidi).nro = -3 Then
                    velpos=vsemifuerte * ajuste
               End If
               If Compas(jmidi).nro = -4 Then
                    velpos=vdebil * ajuste
               End If
               If Compas(jmidi).nro > 0 Then ' marca del numero de compas 1 2 3 4 es el ultimo tiempo del compas
                    velpos=vdebil * ajuste
               End If
               
               If Compas(jmidi).nro = 0 Then
                    velpos=vsemifuerte  ' para midiplano dividiones por partes veremso si se soluciona el sonido
                    ' en la rutina vol , depende de la dur ajusta vol=0 o vol = velpos... no hay problema con los silencios
               End If
          End If
          ' ============= For NB To NA ===============
          For i1=NB To NA
               If i1<= NA-13 Then
                    If (Roll.trk(jmidi, i1).nota >= 1) And Roll.trk(jmidi, i1).nota <= 12  And Roll.trk(jmidi, i1).dur >=1 And Roll.trk(jmidi, i1).dur <= 180 Or Roll.trk(jmidi, i1).dur <= 183 Or Roll.trk(jmidi, i1).dur <= 185 Then
                         Notapiano= i1
                         Notapiano= Notapiano - restar (Notapiano)
                         dura=Roll.trk(jmidi, i1).dur
                         
                         If pmTk(0).ejec=1  Then
                              vel=Roll.trk(jmidi, i1).vol  * ajuste
                         End If
                         ' la duracion me da si suena o no
                         Select CASE Roll.trk(jmidi, i1).dur
                         Case 46 To  90  'silencios
                              vel=0
                         Case 138 To 180  'silencios
                              vel=0
                         Case Else
                              vel=Roll.trk(jmidi, i1).vol
                              If vel=0 Then
                                   vel=CByte(velpos)
                              End If
                         End select
                         
                         If Roll.trk(jmidi, i1).onoff =2 Then
                              NroEventoPista(1)= NroEventoPista(1) +1
                              NroEvento=NroEventoPista(1)
                              If jmidiold > 0 Then
                                   If cntrepe > 0 And jmidiold > jmidi Then ''18-05-2026
                                        jmidiold=comienzo2
                                   End If
                                   tickdif=jmidi-jmidiold
                              End If
                              jmidiold=jmidi
                              WriteVLQ(f, tickdif)
                              temp_byte = 144 + pmTk(ntk).canalsalida: PutByte(f, temp_byte)
                              PutByte(f, CByte(Notapiano) )
                              fileflush(-1)
                              temp_byte = vel:   PutByte(f, temp_byte)
                         End If
                         If Roll.trk(jmidi, i1).onoff= 1 Then
                              NroEventoPista(1)= NroEventoPista(1) +1
                              NroEvento=NroEventoPista(1)
                              If jmidiold > 0   Then
                                   If cntrepe > 0 And jmidiold > jmidi Then ''18-05-2026
                                        jmidiold=comienzo2
                                   End If
                                   tickdif=jmidi-jmidiold
                              End If
                              jmidiold=jmidi
                              
                              WriteVLQ(f, tickdif)
                              temp_byte = 128 + pmTk(ntk).canalsalida: PutByte(f, temp_byte)
                              
                              PutByte(f, CByte(Notapiano))
                              temp_byte = 0:   PutByte(f, temp_byte) '' aca pone velocidad 0!!
                              ''ver como poner la velocidad de off real en caso de ejecucion
                              ''      Print #1,"128 off Notapiano ";Notapiano;" ";  temp_byte ; " vel ", 0
                              fileflush(-1)
                         End If
                         
                         
                    End If
                    
               End If
               
               If i1 > NA-13 Then
                    If Roll.trk(jmidi,i1).nota = 210 Then
                         '   Print #1,"210 leido jmidi",jmidi
                         fileflush(-1)
                         playloop2=SI
                         comienzo2=jmidi
                    End If
                    
                    If Roll.trk(jmidi,i1).nota = 211 Then
                         '    Print #1,"211 leido jmidi",jmidi
                         final2=jmidi
                         ' Print #1, "cntrepe ";cntrepe
                         fileflush(-1)
                         If cntrepe > 0 Then
                              cntrepe -= 1
                         Else
                              cntrepe=Roll.trk(jmidi,i1).vol ' nro repeticiones en vertical +1
                         End If
                         If cntrepe =0 Then
                              final2=MaxPos
                              If finalloop> 0 Then
                                   final2=finalloop
                              End If
                              '     Print #1,"final2 ";final2
                              fileflush(-1)
                         End If
                    End If
               End If
               
               
          Next i1
          
          If playloop=SI And jmidi= finalloop Then
               jmidi=comienzoloop -1
          End If
          If playloop2=SI And jmidi= final2 Then
               jmidi=comienzo2 -1
               If final2=finalloop Then
                    If playloop=SI Then
                         jmidi=comienzoloop -1
                    Else
                         final=MaxPos
                         final2=Maxpos
                         jmidi=final2
                    End If
               End If
          End If
          
     Next jmidi
     
     posicion=comienzo
     '======================
     ' IF hay loop de repeticion se detecta en la posicion final Then
     ' posicion = comienzorepe , con esto vuelvo a repetir un pedazo
     ' o sea el final es el que me indica desde donde debo repetir solo ahce falta
     ' insertar el final en Roll con 2 parametros dede donde repetir cuantas veces y este es el final
     ' =========================l listo algoritmo mañana implemenamos
     '
     jmidi=0:curpos=0
     
     
     Exit Sub
     
     fail:
     Dim errmsg As String
     
     If  Err > 0 Then
          errmsg = "FAIL ESCRIBE A MIDI Error " & Err & _
          " in function " & *Erfn & _
          " on line " & Erl & " " & ProgError(Err)
          Print #1, errmsg ,"jmidi ", jmidi, "i1 ";i1
     End If
     FileFlush (-1)
     
     ' ================================FIN MIDI EVENTOSL <<=================
End Sub

Sub ComprimirExpandirTrack (ppqnviejo As Integer, ppqnnuevo As Integer, ByRef Maxposnuevo As Integer, ByRef tipoderoll As integer )

Dim As Integer MaxposCMP = Maxpos ''no puedo dividir por ppqn porque las notas duran distinto
Dim As Integer x1,y1, x2,y2,x2off1
Dim Trackcmp  (1 To MaxposCMP, 1 To lim3 ) As poli ' tracks para COMPRIMIR
Dim comienzosecuencia As Integer
Dim As single factor=ppqnnuevo/ppqnviejo ' redondeado a entero
Print #1,"factor en comprimirExpandirTrack ";factor
MaxPosnuevo=MaxPos * factor * 10
Print #1,"MaxPosnuevo definimos TrackNuevo con MAx ";MaxPosnuevo  
ReDim Tracknuevo  (1 To MaxPosnuevo,1 To lim3) As poli ' tracks para COMPRIMIR

x2=0
MaxPosCMP=0
For x1 = 1 To Maxpos  

  For y1= 1 To lim3
     'copiapos los on off 
     If Track(ntk).trk(x1,y1).nota > 0 And Track(ntk).trk(x1,y1).dur > 0 And Track(ntk).trk(x1,y1).onoff =2 Then
        If Track(ntk).trk(x1,y1).dur = 185 Then ''es una ejecucion tiene N
           tipoderoll=1
Print #1,"SALIMOS ES UN EJEC"
           Exit Sub  
        Else
           tipoderoll=0 
        EndIf                         
        x2=x2+1  
        comienzosecuencia=1        
        Trackcmp(x2,y1)=Track(ntk).trk(x1,y1)
        Print #1,"x1, Track(ntk).trk(x1,y1).dur ";x1, Track(ntk).trk(x1,y1).dur
        MaxPosCMP=x2
     Else
        If Track(ntk).trk(x1,y1).onoff =1 Or Track(ntk).trk(x1,y1).dur =182 Then
           x2=x2+1  
           Trackcmp(x2,y1)=Track(ntk).trk(x1,y1)
           MaxPosCMP=x2
        Else 
          If comienzosecuencia=0 Then ' copiamos un inicio vacio si lo hay
            X2=X2+1
            Print #1,"X2 ";X2
            MaxPosCMP=x2
            TrackCmp(x2,y1)=Track(ntk).trk(x1,y1) 
            If x2 > 3*PPQN Then
               MESSBOX("AVISO ","NO SE PUEDE COMPRIMIR MAS, LA ESCALA SE REDUJO PERO LOS DATOS NO, INTENTE HACERLO EN UN SOLO PASO EJ 480->24, NO EN DOS PASOS 480->48->24 ")
               Maxposnuevo=-1
               Exit Sub 
            EndIf 
          EndIf
        EndIf    
     EndIf 
  Next y1
 'copiamos final de secuencia

Next x1

Print #1,"MaxPosCMP con los on ";MaxPosCMP

MaxPosNuevo=0 '''borramos para calcular la real de los eventos aunque se uso para dimensionar
' listo vector comprimido ahora debo expandirlo agregando 183 > al 
''final de la duracion
' incrementamos el max proporciona lmente al cambio del ppqn

'EXPANDIR PARA ELLO COPIAMOS EL COMPRIMIDO EN EL NUEVO EXPANDIENDO LO SEGUN
' LA DURACION
 comienzosecuencia=0
 x2=0
For X1 =1 To MaxPosCMP
  For y1=1 To lim3
     If TrackCMP(x1,y1).onoff =2 Then
        comienzosecuencia=1
'' expansion  
       x2=x2+1
   Tracknuevo(x2,y1) = TrackCMP(x1,y1)
' calculamos el onoff1 segun la duracion y lo ubicamos en x2off1
' ajustamos 183 fin de nota >
     x2off1=x2 + DurXTick(TrackCMP(x1,y1).dur)-1
Print #1,"x2off1, DurXTick(TrackCMP(x1,y1).dur) ";x2off1, DurXTick(TrackCMP(x1,y1).dur)
       For i3 As UShort =x2+1  To x2off1  
        Tracknuevo(i3,y1).nota=181 
        Tracknuevo(i3,y1).dur =0 
        Tracknuevo(i3,y1).vol =0 
        Tracknuevo(i3,y1).pan =0 
        Tracknuevo(i3,y1).pb  =0 
        Tracknuevo(i3,y1).patch =0
        Tracknuevo(i3,y1).onoff=0
       Next i3
       '' MaxPosnuevo=MaxPosnuevo+x2off1 
      x2=x2off1
      MaxPosnuevo=x2
     Else
'cada ticks de ppqn  viejo se multiplica o reduce en ppqnnuevo/ppqnviejo
' asi el ultimo lugar x2 sin comenzar la secuencia marcara el comienzo de la 
'' secuencia expandida
      If TrackCMP(x1,y1).onoff =1 Then
         x2=x2+1   
         Tracknuevo(x2,y1) = TrackCMP(x1,y1)
      Else 
       If TrackCMP(x1,y1).dur =182 Then
        x2=x2+1
        Tracknuevo(x2,y1).nota=0 
        Tracknuevo(x2,y1).dur =182 
        Tracknuevo(x2,y1).vol =0 
        Tracknuevo(x2,y1).pan =0 
        Tracknuevo(x2,y1).pb  =0 
        Tracknuevo(x2,y1).patch =0
        Tracknuevo(x2,y1).onoff=0
       EndIf
      EndIf
      MaxPosnuevo=x2
     EndIf
  Next Y1

 
Next x1
MaxPosnuevo=x2
MaxPos=x2
pmTk(ntk).MaxPos=x2

''copiar TrackNuevo en Track
copiaTrackPoliaTrackSec(TrackNuevo() ,ntk, MaxPosnuevo )


End Sub
'-----*************---------------
Sub ComprimirExpandirTrackEjec (ppqnviejo As Integer, ppqnnuevo As Integer, ByRef Maxposnuevo As Integer )

On Local Error Goto fail

Dim As Integer x1,y1, x2,y2,x2off1, finalsec
Dim comienzosecuencia As Integer
Dim As single factor=ppqnnuevo/ppqnviejo ' redondeado a entero
Print #1,"factor en comprimirExpandirTrackEjec ";factor
Print #1,"MaxPos de entrada debe ser mayor si comprimimos de 192 a96 por ej";MaxPos
If factor > 1 Then
   MaxPosnuevo=MaxPos * factor * 3 '' estimado
Else
   MaxPosnuevo=MaxPos 
EndIf

Print #1,"MaxPosnuevo definimos TrackNuevo con MAx ";MaxPosnuevo  
ReDim Tracknuevo  (1 To MaxPosnuevo,1 To lim3) As poli ' tracks para COMPRIMIR


x2=0

''no hay necesidad de crear un comprimido porque la duracion no me da donde
'' esta el off1 , solo hay que nuscar el off1 en linea recta hacia la derecha
'' BuscarFinalNota
Dim As Integer ultimoY1off1,ultimoX2off1, ultimoY1on2
  

Print #1,"ANTES DEL FOR"
FILEFLUSH(-1)
For x1 = 1 To Maxpos  

  For y1= 1 To lim3
     'copiapos los on off 
     If Track(ntk).trk(x1,y1).nota > 0 And Track(ntk).trk(x1,y1).dur =185 And Track(ntk).trk(x1,y1).onoff =2 Then
        x2=x1*factor
          If x2=0 Then x2=1 EndIf

          If comienzosecuencia=0 And x1 >= 1 Then ' copiamos un inicio vacio si lo hay
             comienzosecuencia=1
            If x1=1 Then
               x2=1
            Else  
               X2=X1*factor
               If x2=0 Then x2=1 EndIf
            EndIf 
  
            Print #1,"comienzo en X2 ";X2
FILEFLUSH(-1)
            For i3 As UShort =x1   To x2-1  
              Tracknuevo(i3,y1).nota  =181 
              Tracknuevo(i3,y1).dur   =0 
              Tracknuevo(i3,y1).vol   =0 
              Tracknuevo(i3,y1).pan   =0 
              Tracknuevo(i3,y1).pb    =0 
              Tracknuevo(i3,y1).patch =0
              Tracknuevo(i3,y1).onoff =0
            Next i3
        Tracknuevo(x2,y1).nota=Track(ntk).trk(x1,y1).nota
        Tracknuevo(x2,y1).dur=Track(ntk).trk(x1,y1).dur
        Tracknuevo(x2,y1).vol=Track(ntk).trk(x1,y1).vol
        Tracknuevo(x2,y1).pan=Track(ntk).trk(x1,y1).pan
        Tracknuevo(x2,y1).pb =Track(ntk).trk(x1,y1).pb
        Tracknuevo(x2,y1).patch=Track(ntk).trk(x1,y1).patch
        Tracknuevo(x2,y1).onoff=Track(ntk).trk(x1,y1).onoff
       ultimoY1off1=0
       ultimoX2off1=0  
       ultimoY1on2=y1
          EndIf

'-----------------  
        
        ''x2 de l onoff=2
        x2=x1*factor
        If x2=0 Then x2=1 EndIf
        Tracknuevo(x2,y1).nota=Track(ntk).trk(x1,y1).nota
        Tracknuevo(x2,y1).dur=Track(ntk).trk(x1,y1).dur
        Tracknuevo(x2,y1).vol=Track(ntk).trk(x1,y1).vol
        Tracknuevo(x2,y1).pan=Track(ntk).trk(x1,y1).pan
        Tracknuevo(x2,y1).pb =Track(ntk).trk(x1,y1).pb
        Tracknuevo(x2,y1).patch=Track(ntk).trk(x1,y1).patch
        Tracknuevo(x2,y1).onoff=Track(ntk).trk(x1,y1).onoff
       ultimoY1off1=0
       ultimoX2off1=0  
       ultimoY1on2=y1


        Print #1,"x1, x2 ,Track(ntk).trk(x1,y1).dur ";x1, x2, Track(ntk).trk(x1,y1).dur
FILEFLUSH(-1)
     Else
        If  Track(ntk).trk(x1,y1).dur =182 Then
 'copiamos final de secuencia
           x2=x1*factor
           finalsec=1
        Tracknuevo(x2,y1).nota=Track(ntk).trk(x1,y1).nota
        Tracknuevo(x2,y1).dur=Track(ntk).trk(x1,y1).dur
        Tracknuevo(x2,y1).vol=Track(ntk).trk(x1,y1).vol
        Tracknuevo(x2,y1).pan=Track(ntk).trk(x1,y1).pan
        Tracknuevo(x2,y1).pb =Track(ntk).trk(x1,y1).pb
        Tracknuevo(x2,y1).patch=Track(ntk).trk(x1,y1).patch
        Tracknuevo(x2,y1).onoff=Track(ntk).trk(x1,y1).onoff
  
        EndIf 
     EndIf 
     If  Track(ntk).trk(x1,y1).onoff =1 Then
        x2=x1*factor
        Tracknuevo(x2,y1).nota=Track(ntk).trk(x1,y1).nota
        Tracknuevo(x2,y1).dur=Track(ntk).trk(x1,y1).dur
        Tracknuevo(x2,y1).vol=Track(ntk).trk(x1,y1).vol
        Tracknuevo(x2,y1).pan=Track(ntk).trk(x1,y1).pan
        Tracknuevo(x2,y1).pb =Track(ntk).trk(x1,y1).pb
        Tracknuevo(x2,y1).patch=Track(ntk).trk(x1,y1).patch
        Tracknuevo(x2,y1).onoff=Track(ntk).trk(x1,y1).onoff
        
       ultimoY1off1=y1
       ultimoX2off1=x2  
     EndIf

  Next y1

 
Next x1
Print #1,"FIN DEL FOR "
FILEFLUSH(-1)
If finalsec=0 Then
   Print #1,"x2 MaxPosnuevo "; x2, MaxPosnuevo
   If ultimoY1off1=0 and ultimoX2off1=0 Then '' no hay off1 en la ultima nota  
     x2=x2 + 3*PPQN
     y1=ultimoY1on2
        Tracknuevo(x2,y1).nota=0
        Tracknuevo(x2,y1).dur=182
        Tracknuevo(x2,y1).vol=0
        Tracknuevo(x2,y1).pan=0
        Tracknuevo(x2,y1).pb =0
        Tracknuevo(x2,y1).patch=0
        Tracknuevo(x2,y1).onoff=0
   EndIf

Else

  If ultimoY1off1 > 0 and ultimoX2off1 >0 Then '' no hay off1 en la ultima nota  
    x2=x2 + 6
    y1=ultimoY1off1
        Tracknuevo(x2,y1).nota=0
        Tracknuevo(x2,y1).dur=182
        Tracknuevo(x2,y1).vol=0
        Tracknuevo(x2,y1).pan=0
        Tracknuevo(x2,y1).pb =0
        Tracknuevo(x2,y1).patch=0
        Tracknuevo(x2,y1).onoff=0
  EndIf

EndIf
MaxPosnuevo=x2
MaxPos=x2
pmTk(ntk).MaxPos=x2
Print #1,"MaxPosnuevo  ";MaxPosnuevo
fileflush(-1)
''copiar TrackNuevo en Track
copiaTrackPoliaTrackSec(TrackNuevo() ,ntk, MaxPosnuevo )

fileflush(-1)

  Exit Sub
     
 fail:
     Dim errmsg As String

     If  Err > 0 Then
          errmsg = "FAIL Error ComprimirExpandirEjec " & Err & _
          " in function " & *Erfn & _
          " on line " & Erl & " " & ProgError(Err)
          Print #1, errmsg
          Print #1,"x1 x2 "; x1, x2
     End If
FILEFLUSH(-1)  

End Sub


'--------**********************
Sub CambiaPPQNenRoll (ppqnViejo As Integer, ppqnNuevo As integer)

Dim As Integer nuevaMaxpos = Maxpos * (ppqnNuevo/ppqnviejo)

Dim As inst rollNuevo (1 To nuevaMaxpos, NB To NA )



End Sub

