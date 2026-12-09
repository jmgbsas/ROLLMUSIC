
If NombreCancion > "" And S5=0 Then
     SetForegroundWindow(hwndC)
End If
''Print #1," ROLLCTRLMENU EventNumber !!! ", EventNumber
Select Case EventNumber
Case 1005 ' cargar un roll desde Control con grafico
     If NombreCancion = ""  Then
          If play=SI Or playb=SI Then
               PARAR_PLAY_MANUAL=SI ' DETIENE EL PLAY VEREMOS
               playloop=NO:playloop2=NO
               Sleep 2
          End If
          CANCIONCARGADA=FALSE
          CargaArchivo(Roll, 0)
          NADACARGADO=FALSE
          
          cargaCancion=NO_CARGAR_PUEDE_DIBUJAR
          cierroedit= 0
          carga=1  ' <======= control de Carga
          ROLLCARGADO=TRUE ' aunque este en cancion puedo cargar un roll
          SetGadgetText (TEXT_TOPE,Str(pmTk(0).Maxpos))
          abrirRoll=REABRIR_ROLL_CON_DATOS_CARGADOS
          Terminar=NO_TERMINAR_CON_DATOS_CARGADOS
          If instancia=ARG0_EN_LINEA Then
               DisableGadget(PISTASROLL,0) ' HABILITAMOS LISTA DE PISTAS
          End If
          Dim cadena As String
          cadena= sacarExtension(nombre) ' BUSCA EL PUNTO NO DEPENDE DE LA EXTENSION
          cadena= sacarpath(nombre)
          AddListBoxItem(PISTASROLL, cadena) 'SIN EXTENSION
          CerrarGraficodesdeCtrl=0
          Sleep 20
          If (abrirRoll=REABRIR_ROLL_CON_DATOS_CARGADOS And Terminar=NO_TERMINAR_CON_DATOS_CARGADOS )Then
               Terminar=NO_TERMINAR_BARRE_PANTALLA ' 0 para que empiece a barrer la pantalla
               Print #1,"1 CARGO ROLL PARA cancion o track porque se cerro el grafio antes"
               
               threadloop= ThreadCreate (@RollLoop,CPtr(Any Ptr, p1))
               Print #1,"2 CARGO ROLL PARA cancion o track porque se cerro el grafio antes"
               SetThreadPriority(threadloop , THREAD_PRIORITY_ABOVE_NORMAL) 'nuevo 
               Sleep 100
               SetForegroundWindow(hwnd)
               Exit Do
          End If
          
     End If
     
     
     
     
     'CON ROLL , SIN ROLL
Case 1006, 10061   '<=========== CARGAR CANCION con roll, o sin Roll
     'cargamos todos los tracks
     ' ok anda bien, una vez cagados se permuta en memoria con TAB
     ' o haciedno click en la lista
     '' UseGadgetList(hwndC)
     mensajeEstado="1.0 ROLL GRAFICO NO DEBE ESTAR LEVANTADO, SI LO ESTÁ CIERRE PRIMERO EL GRAFICO BUSQUE LA CARPETA Y ACEPTE"
     
     CTRL100610061 (hMessages ,  "" )
     SetGadgetText (TEXT_GADGET,Str(tiempoPatron))
     mensajeEstado="NO USAR TAB DURANTE PLAY CON MEZCLA DE EJECUCIONES DE TECLADO CON MANUALES, SE CONGELARA LA SECUENCIA"
     If abrirRoll=NO_CARGAR And NombreCancion > ""  Then
          abrirRoll=CARGAR
          cargaCancion=CARGAR_NO_PUEDE_DIBUJAR
          Print #1,"SALE A CARGAR ROLL POR 1ERA VEZ ABRIRROLL=CARGAR_ROLL EXIT DO"
          Exit Do
     End If
     '           Print #1,"termino 1006 va a abrir Roll"
     'kiki SetForegroundWindow(hwnd)
     
Case 10062
     ' LO ABRE ACA PERO ES DEPENDIENTE DE LA VENTANA  DE CONTROL
     ' ESTA NO SE PUEDE CERRAR EL USUARIO LO DEBE SABER
     ' CADA PISTA SE PODRA LEVANTAR UNA POR UNA CON LA OTRAOPCION
     ' SOLO DEBO PASAR LOS PARAMETROS...Y SI MODIFICO ALGO
     ' DEBO GRABAR A DISCO Y ENVIAR ORFEN DE RECARGA DE ESA PISTA EN LA CANCION
     Print #1," CASE 10062 abrirRoll=NO_CARGAR_ROLL And NombreCancion > ", abrirRoll, NombreCancion
     
     CTRL10062 (hmessages )
     SetGadgetText (TEXT_GADGET,Str(tiempoPatron))
Case 10063 ' CARGAR CANCION EN UN ROLL SIN VENTANA DE CONTROL
     ' HAY QUE PASA EL NOMBRE DEL DIRECTORIO NADA MAS,,,Y EL PATH
     ' era la 1063 antigua
     CTRL10063 ()
     ' ----------------------------------------------------------------------
     ' ==> CARGAR TODO SIN GRAFICO
Case 10064
     mensajeEstado="1.0 ROLL GRAFICO NO DEBE ESTAR LEVANTADO, SI LO ESTÁ CIERRE PRIMERO EL GRAFICO BUSQUE LA CARPETA Y ACEPTE"
     Tope=0
     NombreCancion = ""
     
     CTRL100610061 (hMessages , "10064") ' llena la global Tope y NombreCancion
     SetGadgetText (TEXT_GADGET,Str(tiempoPatron))
     Dim lugar As String
     Print #1,"NOMBREcANCION QUE LLEGA, tOPE",NombreCancion, Tope
     If NombreCancion > "" Then
          ' viene de cargar una cancion yvamos a cargar las ejecuciones
          DirEjecSinBarra = NombreCancion
          lugar = NombreCancion +"\EJECS"
          CTRL1016 (lugar)
          SetGadgetText (TEXT_GADGET,Str(tiempoPatron))
     Else
          Exit Select
     End If
     ' ----------------------------------------------------------------
Case 1007 '<============ grabar cancion bosquejo
     ' 26-02-2022 desarrollo debo probar el codigo echo hace mucho
     ' no se si anda bien
     'DESHABILITADO CREO ESTA HACIENDO LIO PROBAR Y SEGUIR
     ' MAS ADELANTE USANDO UNA COPIA DE CANCION PAR NO DESTRUIR LA ACTUAL
     ' voy a incorporar cargar un midi asi tengo una cancion para probar,,
     
     CTRL1007 ()
     
     SetForegroundWindow(hwnd)
Case 10075 '<======== CARGAR UNA PISTA A ROLL PARA EXPORAR A MIDI
     ' DE ESTE MODO PODEMOS ENVIAR EL NOMBRE DE LA PISTA AL ROLL AISLADO
     ' Y CONVERTIR A MID CON EL NOMBRE REAL Y N OEL FANTASIA ARCHIVO.MID
     '--------------------------------------------
     CTRL10075 ( )
     
     Print #1,"ROLLDIR ",ROLLDIR
     Print #1,"nombre  ",nombre
     Shell (" start " + ROLLDIR + "RollMusic.exe "+ nombre)
     SetForegroundWindow(hwnd)
     '--------------------------------------------------------
Case 10076
     ' renombrar una pista de Cancion o borrarla, sera un track y el roll en edicion copia de ese track
     Dim As Integer nroPista
     Dim As String  nroPistaTxt, nomPista
     nroPista=GetItemListBox(PISTASROLL) +1 ' DEVUELVE A PARTIR DE CERO ntoPista a borrar
     
     Print #1,"Case 10076  nroPista a borrar o renombrar ";nroPista
     nomPista  = InputBox("Nombre de Pista " ,"Entre un nuevo Nombre si es nada se borra ",nomPista , , 0 )
     nomPista = Trim(nomPista)
     
     'aca falta que si nompista es "" borrar la pista y mover todo hacia arriba
     ' si la pista estaba en el medio,,,FALTA
     If Len (nomPista) > 0 Then
          Print #1,"Case 10076 calcula len  "; Len (nomPista)
          
          SetListBoxItemText(PISTASROLL,nompista,nroPista-1) ' i1-1
          Dim As String nombreviejo
          nombreviejo=titulosTk(nroPista)
          Print #1,"nombreviejo "; nombreviejo
          titulosTk(nroPista)=nompista
          
          Dim OldName As String
          Dim NewName As String
          Dim result As Integer
          
          OldName = nombreviejo
          
          If InStr(LCase(nompista),".rtk")=0 Then
               NewName = nompista + ".rtk"
          Else
               NewName = nompista
          End If
          Print #1,"Case 10076 OldName ",OldName
          Dim barra As integer
          barra=InStrRev (OldName,"\")
          DirEjecSinBarra=Mid(OldName, 1,barra) ' termina en bara
          Print #1,"Case 10076 NewName ",NewName
          
          Print #1,"RENAME", OldName, DirEjecSinBarra + NewName
          result = Name( OldName, DirEjecSinBarra+ NewName )
          
          Sleep 100
          If 0 <> result Then
               Print #1, "error renaming " & oldname & " to " & newname, result
          Else
               
               
          End If
     End If
     If Len (nompista) = 0 Then
          Print #1,"'borrar pista y comprimir lista de cancion si quedo un hueco.."
          DeleteListBoxItem(PISTASROLL, nroPista-1) 'comprime automatico la lista
          Print #1,"comprimir listas Cancion"
          copiarATemp (titulosTk(nroPista),pistasTk(nroPista))
          BorrarPista (titulosTk(nroPista))
          titulosTk(nroPista)=""
          pistasTk(nroPista)=""
          pmTk(nroPista).desde=0
          pmTk(nroPista).hasta=0
          pmTk(nroPista).NB=0
          pmTk(nroPista).NA=0
          pmTk(nroPista).MaxPos=0
          pmTk(nroPista).posn=0
          pmTk(nroPista).notaold=0
          pmTk(nroPista).Ticks=0
          pmTk(nroPista).portout=portout
          
          ' aca falta borrar de memoria..en la lista se borra facile
          Dim As integer i1,i2
          For f1 As Integer=nropista To Tope-1
               ReDim (Track(f1).trk ) (1 To MaxPosTope,1 To lim3)
               titulosTk(f1)=titulosTk(f1+1)
               Sleep 10
               copiaTrackaTrack (Track(),f1,f1+1)
               copiarPmtkaPmtk(f1 , f1+1)
          Next f1
          titulosTk(Tope)=""
          Tope=Tope-1
          CheckBox_SetCheck(cbxnum(Tope),0)
          clickpista=1
     End If
     
Case 1008 '<======= 3.1 Exportar Pista a midi
     
     '' CTRL10075 ()
     ' getfiles cambiado gracias a Rusia! ja.. intentaremos hacerlo no tan manual
     
     '  con usarmarcoins=4 indicamos habilitar ESCRITURA MIDI EN EL PLAY
     
     ' nombre , hasta, titu, instru ,pid1, usarmarco, nombrecancion
     
     
     usarmarcoins=4
     
     Print #1,"usarmarcoins ", usarmarcoins
     Shell (" start RollMusic.exe "+ Str(desde) +" "+ Str(hasta) +  _
     " Track_"+Str(desde)+"_"+Str(hasta) + " "+Str(instru) + " " + _
     Str(pid1) + " "+ Str(usarmarcoins) )
     SetStateMenu(hmessages,1009,0)
     SetStateMenu(hmessages,1008,1)
     SetStateMenu(hmessages,10081,1)
Case 10081
     usarmarcoins=4
     CTRL10063
     SetStateMenu(hmessages,1009,0)
     SetStateMenu(hmessages,1008,1)
     SetStateMenu(hmessages,10081,1)
     
     ' ---------------------------------------------------------------
Case 1009 '<======= 3.2 Exportar Cancion a midi
     
     
     Print #1, "nombres 1 y 2 "; "secuenciaPLAY.txt archivo.mid"
     'Dim result As Integer
     result = midiconv("secuenciaPLAY.txt", "archivo.mid")
     
     If result = -1 Then
          
          Print #1, "error conv a  archivo.mid"
     Else
          Print #1, "ok conv a  archivo.mid "
     End If
     Print #1, "Exit code midiconv: "; result
     SetStateMenu(hmessages,1008,0)
     SetStateMenu(hmessages,10081,0)
     SetStateMenu(hmessages,1009,1)
     
Case 10091 '<========= Grabar midi directo Sin pasar por TExto ni reproduccion
     ' 11-03-2026 preparacion,,,TEST DE ARMADO DEL MENU PARA UNA GRABACION CUALQUIERA
     mensajeEstado="PROCESANDO PISTA A MIDI..."
     threadmidi0= ThreadCall GrabarRollAmidiTipo0()
     '-----------------
Case 10092 '<========= CARGAR ARCHIO MIDI Y PASARLO A ROLL O RTK O EJEC VEREMOS CUAL
     mensajeEstado="CARGANDO PISTA MIDI..."
     threadCargamidi= ThreadCall CargarMidi()
     '' YA FUNCIONA EL VOLCADO A ARCHIVO AHORA LO DEBO MANEJAR EN MEMORIA
     '' Y CARGARLO EN RTK O ROLL O EJEC
'--------------------------------------------------------
Case 10093  '' 4.8 >X< EN DESARROLLO *CONVERTIR UN ROLL O RTK MANUAL A EJEC")
' A rtk es mas directo creo ES AL REVES QUE DE EJEC A RTK
'1) HAY QUE LLENAR TOCAPARAM TOCAPARAM2 Y TOCA CON LOS DATOS DE RTK O ROLL
'' DESDE //////////////// BOTON NEGRO STOP EJEC  , GRABA A DISCO //////////////////
''EN EL  STOP CARGA EN ESOS VECTORES LO  QUE DEJO EN CARGAIN EL MYCALLBACK
''AHORA HAY QUE HACER LO MISMO PERO CARGAIN SERIA EL RTK O UN ROLL , O SEA
'' TOCA RECIBE DE <---- RTK O ROLL -.- 10-07-2026 SEGUIR YA ESTA CLARO COMO HACERLO
''al convertir a ejec desde roll o rtk
''usar el check automatico Rollmusic.bas linea 637
'' If tocatope < 32   Then
''  For k=1 To tocatope+1
 
''de ese modo al querer convertir lo primero sera pedir un nombre si
''no lo tiene o usar el del Roll o Rtk cargado! y si esta en una cancion tambien

Dim K1 As Integer
tocatope=tocatope+1
'tocaparam(k).nombre longitud 29 no  contiene el path
' nompista no tiene el path en ejec, y en roll, rtk y Titulos si lo tiene 
'--> reponer y corregir ====>> tocaparam(k).nombre=Titulos(ntk).nombre
   CTRL1209(K1)


'-------------------------------------------------------
Case 1010 '<================ Cargar Pista externa a cancion
     
     '        Print #1,"entro a 1010 Cargar Pista externa a cancion"
     FUNCMENU="AGREGARTK"
     CTRL1010 (salida )
     If salida =1 Then
          salida=0
          Exit Select
     End If
     
     SetForegroundWindow(hwnd)
     '-----------------------------------------------------------------------
Case 1011 ' <======= Grabar una Pista de la Cancion con modificaciones, que son tracks
     '        print #1,"entro a 1011 esto lo hace menu de Roll tambien" '' jmg probar es nuevo...
     ' copiamos logica Rolla Track
     '         print #1, "Click Grabando a disco pista modif con GrabarRollaTrack ",nombre
     Dim As String nombreg
     ROLLCARGADO=FALSE
     If NombreCancion > ""  Then
          GrabarRollaTrack(0,0,"grabartrkcancion")
     End If
     MenuNew=MENU_INICIAL
     cierroedit= 0
     carga=1
     SetForegroundWindow(hwnd)
     '-----------------------------------------------------------------------
Case 1012 ' <======  Copia una pista a otra  nueva nueva
     Print #1,"//////////////////////////////////////////////////////////////////////////"
     Print #1,"///====>>>entro a 1012 Grabar Pista Como, Copia una pista a otra  nueva nueva"
     Print #1,"//////////////////////////////////////////////////////////////////////////"
     FILEFLUSH(-1)
     CANCIONCARGADA =TRUE
     CTRL1012 (SALIDA)
     
     If SALIDA=1 Then
          salida=0
          Exit Select
     End If
     '-----------------------------------------------------------------------
Case 1014  ' <============= TRACK A ROLL
     ' SIMPLEMENTE LLAMA DOS VECES LA FUNCION DE GRABAR LA 1ERA CAMBIA LA EXTENSION DE
     ' RTK A ROLL Y LA 2DA BIFURCA POR .ROLL Y GRABAR EL ROLL() QUE ESTARA CARGADO
     ' CON EL RACK SELECCIONADO ANTES DE GRABAR O SEA PARA GRABAR UN TRACK DE CANCION LA
     ' SELECCIONO PARA QUE SE VEA EN ROLL GRAFICO Y LO  GRABO SENCILLITO
     If intentos=0 Then
          LLAMA_GRABAR_ROLL("CASE1014",intentos)
     End If
     Sleep 1000,1
     intentos=0
     SetForegroundWindow(hwnd)
     '-----------------------------------------------------------------------
Case 1015 '<========== Grabar MIDI-In aca sera para grabar
     ' EN ejecuciones, CON CANCION CARGADA NO GRABA NADA(reveer esto), la grabacion se hace en STOP SIN CANCION
     ' solo graba la pista checkeada en columna G de Ejecuciones, no hace nada
     ' si ninguna pista G esta seleccionada
     Print 1,"GRABA MIDI IN EN CASE 1015  "
     '--------------------------
     ' preparamos para grabar la pista por cambio de patch
     CTRL1015 ()
     '-----------------------------------------------------------------------
Case 1016 '<============Cargar MIDI-IN CARGAR PISTAS DE EJECUCION *.EJEC
     ' deberia borrar la cancion cargada ??? creo que si totdavia no ejecuta
     ' ambas cosas a la vez,,,,,debo al menos poner dos opciones mas
     ' borrar cancion cargada y borrar ejecucion cargada
     ' LA GLOBAL HIJA DE PUTA DirEjecSinBarra SE BORRA AL REGRESAR DE CTRL1016
     ' DEBO USAR UNA VARIABLE AUXILIAR MAS AL PEDO NI MIERDA ES GLOBAL
     ' corregir: al cargar archivos de ejecucion no se puede seguir agregando
     ' pistas de ejecucion en forma correcta revisar 29-11-2024, debo recrear
     ' el estado final de todas las variables, de cuando se grabaron las secuencias,,,
     Dim lugar As string
     
     CTRL1016 (lugar)
     DirEjecSinBarra = lugar
     Exit Select
     '---------------------------------------
Case 10165 ' CARGAR UN SOLO ARCHIVO DE EJEC
     Dim lugar As string
     If ubiejec > 0 Then
          CTRL10165 (lugar, "BATCH")
          ubiejec=0
     Else
          CTRL10165 (lugar, "ONLINE")
     End If
     DirEjecSinBarra = lugar

Case 10166 ''BORRAR UNA EJEC EN PANTALLA 
' SELECCIONARLA Y BORARLA
       CTRL10166 ()     
     '-----------------------------------------------------------------------
Case 1017 'renombrar pista ejecucion y borrado si el nombre es cadena vacia
 ''MUY MOLESTO NO HAY TOOLTIP PARA ITEM MessBox("","SOLO LA GRABACION 1015 GUARDA EL NOMBRE EN EL ARCHIVO")
''NOTA SOLO LA GRABACION COLOCA EL NOMBRE DENTRO DEL ARCHIVO
     mensajeEstado="5.2 Menu Archivo, No Graba el Nombre dentro del Achivo para eso usar además Grabar en 5.0, el nombre guardado se usa en la carga aunque el archivo fisico tenga nombre diferente"   
StatusBarGadget(BARRA_DE_ESTADO, mensajeEstado)
     Print #1,"Case 1017 GRABA UNO SOLO O TODOS??? NO ES UN LOOP PORQUE HACE LOOP?"
     Print #1,"**********************************************************************"
     Dim As String nomPista
     ' VAMOS A USAR GetItemListBox PARA NO NECESITAR DESCHEQUEAR LO CUAL
     ' ES ENGORROSO LO MISMO HAREMOS PARA PORT OUT IN ETC RECORRER LSO CHECK
     ' NO ES UN METODO COMODO PARA EL USUARIO QUEDEBE DEJAR SOLO UN CHECK Y BORRAR
     ' EL RESTO..
     GrabarEjec=HabilitaGrabar ''permite que se pueda grabar y detener el play
     Dim As Integer nroPista
     Dim As String  nroPistaTxt
     nroPista=GetItemListBox(PISTASEJECUCIONES) +1 ' DEVUELVE A PARTIR DE CERO
     
     Print #1,"Case 1017  nroPista ";nroPista
     nomPista  = InputBox("Nombre de Pista " ,"Entre un nuevo Nombre ",nomPista , , 0 )
     nomPista = Trim(nomPista)
     
     'aca falta que si nompista es "" borrar la pista y mover todo hacia arriba
     ' si la pista estaba en el medio,,,FALTA
     If Len (nomPista) > 0 Then
          Print #1,"Case 1017 calcula len  "; Len (nomPista)
          SetListBoxItemText(PISTASEJECUCIONES,nompista,nroPista-1) ' i1-1
          Dim As String nombreviejo
          nombreviejo=tocaparam(nroPista).nombre
          Print #1,"nombreviejo "; nombreviejo
          tocaparam(nroPista).nombre=nompista
          pgmidi.tocap.nombre=nompista ''<== le puso el nombre nuevo y entonces??
          Dim tocap As ejecparam = tocaparam(nroPista)
          ReDim toc.trk(1 To tocap.maxpos)
          Print #1,"tocap.maxpos ";tocap.maxpos
          For j As Integer =1 To   tocap.maxpos
               toc.trk(j).modo=Toca(nroPista).trk(j).modo
               toc.trk(j).nota=Toca(nroPista).trk(j).nota
               toc.trk(j).vel=Toca(nroPista).trk(j).vel
          Next j
          pgmidi.toc   = toc
          pgmidi.tocap = tocap
          Print #1,"ctrl1017 rename pgmidi.tocap.nombre ",pgmidi.tocap.nombre
          
          Dim OldName As String
          Dim NewName As String
          Dim result As Integer
          
          OldName = nombreviejo
          
          If InStr(LCase(nompista),".ejec")=0 Then
               NewName = nompista + ".ejec"
          Else
               NewName = nompista
          End If
          Print #1,"Case 1017 OldName ",OldName
          Print #1,"Case 1017 NewName ",NewName
          
          Print #1,DirEjecSinBarra+"\"+OldName, DirEjecSinBarra+"\"+NewName
          result = Name( DirEjecSinBarra+"\"+OldName, DirEjecSinBarra+"\"+ NewName )
          
          Sleep 100
          If 0 <> result Then
               Print #1, "error renaming " & oldname & " to " & newname, result
          Else
               GrabarMidiIn(pgmidi,nroPista)
          End If
     End If
     If Len (nompista) = 0 Then
          Print #1,"'borrar pista y comprimir lista de ejecs si quedo un hueco.."
          DeleteListBoxItem(PISTASEJECUCIONES, nroPista-1)
          Print #1,"comprimir listas ejec"
          CTRL10166() '''veremos que pasa...en los test
          ReordenarContenidoEjecs (nroPista )
          ''no hace falta lalista comprime automaticamente!!
          '' solo hay que borar de disco y renombrar!!!
             '''comprimirListaEjecs(nroPista)
          ' =========>>>>> corregir  comprimirListaEjecs(nroPista)
          ' anda mal, para que los datos que queden en el vector sean tal cual como
          ' lo deja la lista o sea sacar el agujero de la pista 2 si se ha borrado
          ' la 2 y en el lugar de la 2 poner los datos de la 3 y tocatope restarle 1
          ' y borrar los datos de la 3 , luego si  se puede renombrar la 3 a 2
          ntoca=nroPista
          
          If tocatope < 0 Then tocatope=0
     End If

Case 10171  'BORRAR TODAS LAS PISTAS DE EJECUCION SELECCIONADAS
''ok anda bien 10-08-2026
     Print #1,"Case 1017 GRABA UNO SOLO O TODOS??? NO ES UN LOOP PORQUE HACE LOOP?"
     Print #1,"**********************************************************************"
     GrabarEjec=HabilitaGrabar 'permite que se pueda grabar y detener el play
     For j3 As Short =1 To tocatope 
       CheckBox_SetCheck( cbxejec(J3),1)
     Next j3
     Sleep 1  
     For J3 As Short = tocatope To 1 Step -1 
        If  CheckBox_GetCheck( cbxejec(Ix))= 1 Then 
              '''''nroPista=GetItemListBox(PISTASEJECUCIONES) +1 ' DEVUELVE A PARTIR DE CERO
          '''Print #1,"'borrar pista y comprimir lista de ejecs si quedo un hueco.."
          DeleteListBoxItem(PISTASEJECUCIONES, J3-1)
            CheckBox_SetCheck( cbxejec(J3),0)
            ''''   ReordenarContenidoEjecs (J3 )''' las no borradas mueve los datos a los lugares vacios
            tocatope=tocatope-1
            ntkp=ntkp -1
            TopeEjec=TopeEjec-1
          CTRL10166() '''borra contenido de la seleccioada
         EndIf
     Next J3

'''''     CTRL10166() '''veremos que pasa...en los test
      If tocatope < 0 Then tocatope=0   End If
      If ntkp       < 0 Then ntkp=0        End If
      If TopeEjec < 0 Then TopeEjec=0  EndIf
      If ntoca      < 0 Then ntoca=0      End If
 '-----------------------------------------------------------------------
     '           Case 1018 '  cargar archivo midi plano con fracturacion
     ' NOSE USA PRO AHORA
     '       If  abrirRollCargaMidi =0 Then
     '           CANCIONCARGADA=False
     '           ''cargaCancion=0
     '           param.encancion=0
     '           EstaBarriendoPenta=1
     '           threadloop= ThreadCreate (@RollLoop,CPtr(Any Ptr, p1))
     '       End if
     '       ''RollLoop ( param)
     '       abrirRollCargaMidi=1 'solo una vez levanta roll grafico
     '       Sleep 100
     '         nombre=""
     '         Dim As Integer confrac=1 ' con fracturacion
     '         cargarMidiPlano (confrac)
     '         Parar_De_Dibujar=0
     '        SetForegroundWindow(hwnd)
     
     '             Exit Select
     '-----------------------------------------------------------------------
Case 10181, 1018 '  cargar archivo midi plano sin fracturacion
     Dim As Integer externo=0 ' sin fracturacion
     If EventNumber = 10181 Then externo=0 EndIf
     If EventNumber = 1018 Then externo=1 EndIf
     
     If  abrirRollCargaMidi =0 Then
          CANCIONCARGADA=False
          ''cargaCancion=0
          param.encancion=SIN_CANCION
          EstaBarriendoPenta=1
          threadloop= ThreadCreate (@RollLoop,CPtr(Any Ptr, p1))
     End if
     ''RollLoop ( param)
     abrirRollCargaMidi=1 'solo una vez levanta roll grafico
     Sleep 100
     nombre=""
     
     cargarMidiPlano (externo)
     Parar_De_Dibujar=NO
     SetForegroundWindow(hwnd)
     
     Exit Select
     '-----------------------------------------------------------------------
     
Case 1019  ''<============= Archivo->SALIR, control TERMINA ROLL
     'eventM=eventrbdown
     
     ' no funciona si hay loop en listapista por popup menu ,,no hay caso
     ' ni poniendo end 0.. nada de nada ni engañando forzando eventC a close ni
     ' eventM a EVENTRBdown nada de nada, no pasa nunca por aca solo obedece
     ' a un eventClose en EventC, el cual hay que pulsar dos veces para este caso
     
     If play=SI Or playb=SI Or Cplay=SI Or playEj=SI Then 'rollLroop esta levantando en play
          PARAR_PLAY_MANUAL=SI   ' si hay algun play los manda  a detener
          PARAR_PLAY_EJEC=SI
          terminar=TERMINAR_POR_ESCAPE ' 1 va a usar SC_ESCAPE para terminar
          Exit Do
     Else  ' rollLoop se cerro el grafico no tengo el sc_escape, se supone que no hay play pero podria haberlo
          PARAR_PLAY_MANUAL=SI   ' si hay algun play los manda  a detener
          PARAR_PLAY_EJEC=SI
          terminar=TERMINAR_POR_LOOP_PRINCIPAL ' aca veo como salgo
          Exit Do
     End If
     
     
     '-----------------------------------------------------------------------
Case 1020 ' <=========== Entrar Nombre o Título de la Cancion
     NombreCancion = ""
     pathdir=""
     EntrarNombreCancion(NombreCancion)
     
     '-----------------------------------------------------------------------
Case 1021 ' <=========== Entar Tempo
     menuOldStr="[TEMPO]"
     nombreArchivo="0"
     thread3= ThreadCall EntrarTeclado()

Case 1023
     menuOldStr="[MINUTOS]"
     nombreArchivo="0"
     thread3= ThreadCall EntrarTeclado()
         
     
     '-----------------------------------------------------------------------
Case 1025 ' <======== Crear un directorio de Cancion con Pistas separadas
     CrearDirCancion (NombreCancion)
     If NombreCancion > "" Then
          param.encancion=CON_CANCION
     End If
     
     '-----------------------------------------------------------------------
Case 1028 ' <========== seleccion octavas menores a 1 9
     mensajeEstado="AUNQUE LA OCTAVA QUE APARECE SEA LA INDICADA VUELVA A SELECCIONARLA"
StatusBarGadget(BARRA_DE_ESTADO, mensajeEstado)
'''Print #1,"1) ctrl 1028 desde hasta, NB,NA "; desde, hasta, NB, NA
     If pmTk(ntk).desde=0 Then
     Else
          pmTk(ntk).desde=desde
     End If
     If pmTk(ntk).hasta=0 Then
     Else
          pmTk(ntk).hasta=hasta
     End If
 ''terminar=NO_TERMINAR_CON_DATOS_CARGADOS: Parar_De_Dibujar=SI
     detenerpantalla()
     thread3 = threadcall seloctava (desde, hasta)
'''Print #1,"2 ) ctrl 1028 desde hasta, NB,NA "; desde, hasta, NB, NA
     ThreadWait thread3
     For p1 As UByte = 0 To Tope
          pmTk(p1).desde=desde
          pmTk(p1).hasta=hasta
     Next p1
     
     *po = hasta -1
     posn=1
     NB => 0 + (desde-1) * 13
     NA => 11 + (hasta-1) * 13


'''Print #1,"3 ) ctrl 1028 desde hasta, NB,NA "; desde, hasta, NB, NA
     ''fileflush(-1)       
     CambiarDim(1)
     param.ubiroll=ubiroll
     param.ubirtk=ubirtk
     posn=1
''terminar=NO_TERMINAR_BARRE_PANTALLA : Parar_De_Dibujar=NO
     arrancarpantalla()
     
     '-----------------------------------------------------------------------
Case 1031 ' <========  SELECCION DE CANAL DE LA PISTA (10 DRUMS)
     '-----------------------------------------------------------------------
Case 1040 ' <========== seleccion de instrumento por orden Alfabetico
     '' este da problemas lo tuve que traaer de nuevo ojo
     ''        CTRL1040
     selInstORdenAlfa (instru,"ROLL", ntk)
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
     pmTk(ntk).patch=CUByte(instru)
     pmTk(0).patch=CUByte(instru)
     ' grabar la pistacomo en 1011
     Print #1, "CTRL1040 Grabando inst a disco, instru ",nombre,instru
     
     If (CANCIONCARGADA =TRUE Or TRACKCARGADO =TRUE) And ROLLCARGADO=FALSE Then
          NADACARGADO=FALSE
          If NombreCancion > ""  And MAxPos > 2 Then
               GrabarRollaTrack(0,0,"grabartrkcancion")
          End If
     Else
          If MaxPos > 2  And ROLLCARGADO=TRUE  Then
               If BACKUP=SI Then
                    If intentos=0 Then
                         LLAMA_GRABAR_ROLL("",intentos)
                    End If
                    Sleep 1000
               End If
               /'      Print #1," nombre,  ANTES DE LLAMAR GRABARROLL " ;nombre
               Dim  As Integer errorgrabr=3,intentos=0,length=0
               ' MODELITO DE MANEJO DE ERROR ESTUPIDO DE  ARCHIVO PELOTUDO JAJAJ
               'en general requiere dos intentos para grabar, sino deja el archivo vacio un plomo de mierda
               ' el errorgrabar no sirve de nada porque puede venir en 0 pero el archivo vacio
               Do
               intentos=intentos +1
               If intentos > 5  Or length > 0 Then ' 5 INTENTOS MAXIMO
               Exit Do
               Else
               errorgrabr= GrabarRoll ()
               length = FileLen(nombre)
               Print #1,"tamaño archivo ",length
               
               End If
               
               
               
               ' no el undo dolo se debe borrar al ahcer nuevo creo
               Loop
               Print #1,"NUMERO DE INTENTOS AL GRABAR ROLL "; intentos -1
               Print #1,"error final "; errorgrabr
               Print #1,"tamaño archivo ",length
               
               
               ' FIN MODELITO DE MANEJO DE ERROR ESTUPIDO DE ARCHIVO PELOTUDO
               '/
          End If
     End If
     MenuNew=MENU_INICIAL
     cierroedit= 0
     carga=1
     
     
     '-----------------------------------------------------------------------
Case 1050 ' <=========== seleccion de instrumento por orden Numerico
     ' NO FUNCIONA
     ''  CTRL1050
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
     
     pmTk(0).patch=CUByte(instru)
     pmTk(ntk).patch=CUByte(instru)
     ' grabar el track
     '         print #1, "Click Grabando inst a disco pista con GrabarRollaTrack(0) ",nombre
     Dim As String nombreg
     
     If CANCIONCARGADA =TRUE  Or TRACKCARGADO =TRUE Then
          If NombreCancion > ""  And MAxPos >2 Then
               GrabarRollaTrack(0,0,"grabartrkcancion") ' ???? cancelara???
          End If
     Else
          If MaxPos > 2  And ROLLCARGADO  Then
               If intentos=0 Then
                    LLAMA_GRABAR_ROLL("",intentos)
               End If
               Sleep 1000
               intentos=0
          End If
     End If
     
     MenuNew=MENU_INICIAL
     cierroedit= 0
     carga=1
     
     
     '----------------------------------------------------------
Case 1051 ' PANEO DE UN CANAL
     If CANCIONCARGADA =TRUE  Then
     Else
          'midisal = midiout(portout)
          ntk=0
     End If
     portsal=pmTk(ntk).portout
     ' If abrirRollCargaMidi=2 Then
     '    SetForegroundWindow(hwnd)
     '    Sleep 2
     ' EndIf
     menuOldStr="[PAN]"
     threadpan=threadCall EntrarTeclado()
     '''ThreadWait threadpan
     
     Print #1,"///----SEL 1051 pan Globalpan ",Globalpan
     '''Paneo (GlobalPan,pmTk(ntk).canalsalida,pmTk(ntk).portout)
Case 1052 ' REVERVERACION DE UN CANAL
     If CANCIONCARGADA =TRUE  Then
     Else
          'midisal = midiout(portout)
          ntk=0
     End If
     
     menuOldStr="[ECO]"
     threadeco=threadCall EntrarTeclado()
     '''ThreadWait threadeco
     
     '' If abrirRollCargaMidi=2 Then
     '' SetForegroundWindow(hwnd)
     '' EndIf
     Print #1,"///----SEL 1052 ECO GlobalECO ",Globaleco
     
Case 1053 ' CORO /CHORUS
     If CANCIONCARGADA =TRUE  Then
     Else
          'midisal = midiout(portout)
          ntk=0
     End If
     
     ''If abrirRollCargaMidi=2 Then
     ''   SetForegroundWindow(hwnd)
     ''   Sleep 2
     ''EndIf
     menuOldStr="[CORO]"
     threadcoro=threadCall EntrarTeclado()
     '''ThreadWait threadcoro
     
     Print #1,"///----SEL 1053 CORO Globalcoro ",Globalcoro
     
     
     '-----------------------------------------------------------------------
Case 1060 ' <========== crea track y reemplaza al existente en la edicion
     CerrarGraficodesdeCtrl=0
     Sleep 20
Print #1,"CASE 1060 abrirRoll,  Terminar "; abrirRoll, Terminar
FILEFLUSH(-1)
     If NombreCancion > ""  Or (abrirRoll=REABRIR_ROLL_CON_DATOS_CARGADOS And Terminar=NO_TERMINAR_CON_DATOS_CARGADOS )Then
          Terminar=NO_TERMINAR_BARRE_PANTALLA ' 0 para que empiece a barrer la pantalla
          Print #1,"1 CARGO ROLL PARA cancion o track porque se cerro el grafio antes"
          
          threadloop= ThreadCreate (@RollLoop,CPtr(Any Ptr, p1))
      SetThreadPriority(threadloop , THREAD_PRIORITY_ABOVE_NORMAL) 'nuevo 
          Print #1,"2 CARGO ROLL PARA cancion o track porque se cerro el grafio antes"
          Sleep 100
          SetForegroundWindow(hwnd)
          Exit Do
     Else
          If NombreCancion = ""  Then
               TextGadget(TEXT_METRONOMO_RETARDO,108, 750,100,20,"Retraso M "+Str(retrasoMetronomoRoll))
               retrasoMetronomo=retrasoMetronomoRoll
         FILEFLUSH(-1)
               CTRL1060 salida
               If salida = 1 Then
                    salida=0
                    SetForegroundWindow(hwnd)
                    Exit Do
               End If
          End If
          
     End If
     
     '-----------------------------------------------------------------------
Case 1061 ' <====== crear pista en cancion con lo elegido
     Print #1,"Case 1061, instancia ",instancia
     CTRL1061 (SALIDA)
     Print #1,"Case 1061, SALIDA  ",SALIDA
     CANCIONCARGADA=TRUE
     NADACARGADO=FALSE
     If SALIDA = 1 Then
          salida=0
          Exit Select
     End If
     
     Exit Do
     
     ' FALTA CREAR LA PISTA !!! jmg ERO PUEDO USAR UNA PISTA YA CREADA EN 1011
     ' la graba igual desde roll parece pero debe ser en orden
     
     '-----------------------------------------------------------------------
Case 1062 ' <======== crear instancia independiente sin control
     ' ponerle diferente color y/o tamaño para poder distinguirlo ademas de l nombre
     ' estudiar si puedo hacer IPC entre Menus de GUI pero son loop tambien no creo.
     '''Print #fa1,pd1
     ' debo levantar como antes un Rollmusic grafico solamente,
     Print #1,"CALL ROLLLOOP 1062 INSTANCIA INDEPENDIENTE pid1 ",pid1
     Shell (" start RollMusic.exe "+" "+Str(desde)+" "+ Str(hasta) + " "+ "Track_"+Str(desde)+"_"+Str(hasta) + " "+Str(instru) + " " +Str(pid1) )
     '''si uso -> ''+ " "+ Str(usarmarcoins)) levanta el online !!
     ''Print #1, "/// ubiroll ubirtk ", ubiroll,ubirtk
     
     
     '-----------------------------------------------------------------------
     ' aca debo tomar de la seleccion del usuario con ctrl+p por ejemplo sobre
     ' una pista y tomar los parametros de la cancion cargada de esa pista
     ' y enviarla a un grafico para que la vea o toda la cancion !!!
     '-----------------------------------------------------------------------
Case 1063 'generador de secuencias para dictado musical notas contiguas
     CTRL1063 () ' SE GENERA SOBRE ROLL GRAFICO
     
Case 10631 '<=== Metronomo para Cancion o Pista
     metronomo_si=0 ' evitamos que suenen los 2 metronomos ejec y pistas rtk/roll
     metronomoPistas_si=GetStateMenu(hmessages,10631)
     Select Case metronomoPistas_si
     Case  3
          metronomoPistas_si=0
          SetStateMenu(hmessages,10631,0)
     Case 0
          metronomoPistas_si=3
          SetStateMenu(hmessages,10631,3)
          
     End Select
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
     ' //////////////////////  P_A_T_R_O_N_E_S   ////////////////
     '-----------------------------------------------------------------------
Case 1065 ' <========= Nombre del PatrOn
     Dim As String patronPorOmision
     patronPorOmision=nombrePatron
     nombrePatron = InputBoxJmg("Nombre del Patron Nuevo" ,"Entre un Nombre ",patronPorOmision, ES_MULTILINE + ES_AUTOVSCROLL,0  )
     
     '-----------------------------------------------------------------------
Case 1066 ' <========== numero de compases del patron
     Dim As String nroCompasesPatronOmision
     nroCompasesPatronOmision=Str(nroCompasesPatron)
     nroCompasesPatron = CInt(InputBoxJmg("Numero de Compases del Patron" ,"Entre un Numero ",nroCompasesPatronOmision, ES_MULTILINE + ES_AUTOVSCROLL,0  ))
     
     '-----------------------------------------------------------------------
     
Case 1066 '<======== SECUENCIA DE PATRONES DE EJECUCION
     CrearSecuenciaPatrones()
     '-----------------------------------------------------------------------
Case 1068
     CTRL1068 (hmessages)
     
Case 1070
     ctrl1070(hmessages)
     
     SetForegroundWindow(hwnd)
     '-----------------------------------------------------------------------
Case 1071
     CTRL1071(hmessages)
     
     SetForegroundWindow(hwnd)
Case 1072
     nombreArchivo="0"
     menuOldStr="[SEPARA]"
     thread3= ThreadCall EntrarTeclado()
     '''ThreadWait thread3
     ' CANCELA EN GUI     Case 1073 ' superponer un Track sobre el track actual en una cancion
     ' esto permite ver la armonia entre dos tracks (podremos poner mas con otros colores-> violaceo (implementado), celeste, verde, amarillo )
     '             menuOldStr="[NUMTRAK]"
     '             thread3= ThreadCall EntrarTeclado()
     '             ThreadWait thread3
     '             superposicion=SI
     '             VerTrack(Track(), numtk)
     
Case 1074 ''<== Parametros de Roll y Track(0) en memoria
     
     '-----------------------------------------------------------------------
Case 1080 ' tempo
     nombreArchivo="0"
     menuOldStr="[TEMPO]"
     thread3= ThreadCall EntrarTeclado()
     
     SetGadgetText (TEXT_GADGET,Str(tiempoPatron))
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1081 ' factor de multi tempo
     nombreArchivo="0"
     menuOldStr="[FACTOR]"
     thread3= ThreadCall EntrarTeclado()
     '''ThreadWait thread3
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1088 ' Ritmo
     nombreArchivo="0"
     menuOldStr="[RITMO]"
     thread3= ThreadCall EntrarTeclado()
     '''ThreadWait thread3
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 10881 ' Ajuste de cantidad de pulsos con sonido
     menuOldStr="[CPCS]"
     thread3= ThreadCall EntrarTeclado()
    tic=0
     ''ThreadWait thread3
     
     '-----------------------------------------------------------------------
Case 10882 ' Ajuste de cantidad de pulsos sin sonido
     menuOldStr="[CPSS]"
     thread3= ThreadCall EntrarTeclado()
   tic=0
     ''ThreadWait thread3
     
     '-----------------------------------------------------------------------
Case 10883 ' Reset de cantidad de pulsos y parada del metronomo
     CPCS=0:CPSS=0:GUARDOCPCS=0:GUARDOCPSS=0:cadenapulsos=""
   terminar_metronomo=1
   ''Sleep 100 ' para que tenga efecto la detencion
   '''terminar_metronomo=0 ' habilitamos metronomo , funcionara?, si porque el metronomo esotro thread
   medio_metronomo_on=FALSE
   tic=0
   volalto=1
   MOV_FLAG=0
     '------------------------------------------------------------
Case 10884 ' PULSOS EN UNA CADENA DE  ENTRADA
     
     thread3= ThreadCall CTRL10884 (cadenapulsos)
     tic=0 ' habilito boton metronomo por las dudas si quedo deshabilitado
     
     
     '-----------------------------------------------------------------------
Case 1090 ' Reproducir cancion
     SetGadgetstate(BTN_ROLL_PARAR, BTN_LIBERADO)
     ReproducirTodasLaSPistas()
     '         If CPlay = NO And playb = NO And MaxPos > 2  Then
     '            GrabarPenta=0:naco=0:naco2=0 ''dela version F jmgjmg
     '
     '            If NombreCancion > "" And Cplay=NO Then
     '              ' If play=SI Or playb=SI Or playEj = SI Then
     '              '    PARAR_PLAY_MANUAL=SI ' DETIENE EL PLAY
     '              '    PARAR_PLAY_EJEC=SI ' DETIENE EL PLAY
     '              '    playloop=NO:playloop2=NO
     '              '    play=NO : playb=NO
     '              '    Sleep 20 ' durante este sleep el programa lee o nota el cambio de PARAR_PLAY...???
     '              ' EndIf
     '              grabariniciotxt(NombreCancion, CANCION)
     '              thread1 = ThreadCall  PlayCancion(Track())
     '               If maxgrb > 0 And playEj= NO Then
     '                  p=@ntoca
     '                  playEj= SI
     '                  threadG  = ThreadCall  PlayTocaAll (p)
     '               EndIf
     '
     '
     '           EndIf
     '       EndIf
     '    Dim As Any Ptr thplayC = ThreadCall  playCancion(track())
     '    PARAR_PLAY_MANUAL = 1
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '---------------------------------------------------------------------
Case 10901
      CTRL10901()
/'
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
'/

Case 10911
     
     Dim As Integer vertical=0 ,d1, kk
     vertical=12+(hasta-2)*13+hasta ' para 9 -> 112
     Dim ind3 As Integer = lim2 +1
     
     'Print #1,"ajustado repeind ",vertical  98
     ''If pasoZona1 > 0 And pasoZona2 > 0 Then
     ''BORRA TOAS LAS REPETICIONES
     For d1 = 1  To pmTk(ntk).MaxPos ''' pasoZona1 To pasoZona2
          Roll.trk(d1,vertical).nota = 0 ' comienza repeticion en pasozona1
          Roll.trk(d1,vertical).vol = 0  ' nro de repeticiones
          For kk=1 To Tope
               Track(kk).trk(d1, ind3).nota = 0
               Track(kk).trk(d1,ind3).vol =0
          Next kk
     Next d1
     
     ''Else
     '' MessBox ("Para Borrar Repeticiones", "Debe entrar una zona de campases, Ctrl-clik en comienzo y Ctrl-click final")
     ''EndIf
     '-----------------------------------------------------------------------

Case 1091 ' <=========== Repeticiones de un nro de compases
     If pasoZona1 > 0 And pasoZona2 > 0  Then
          menuOldStr="[NROREP]"
          nombreArchivo="0"
          thread3= ThreadCall EntrarTeclado()
          '''ThreadWait thread3
     Else
          MessBox ("Repeticiones", "Debe entrar una zona de campases, Ctrl-clik en comienzo y Ctrl-click final")
     End If
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
Case 1092 ' abrir un midi-in ...con callback y un portout por omision
     'Reproducir MIDI-IN (teclado) por  MIDI-OUT. Abre Puerto MIDI-IN
     ' no depende del numero de pista de ejecucion,sino del portin solamente,,,
     ' es para tocar en un teclado midi y poder escuchar o grabar
     'Reproducir MIDI-IN (teclado) por  MIDI-OUT. Abre Puerto MIDI-IN
     ''ANTES BLOQUEA messageCallBack(3)=127
     CTRL1092 ()
     
     '----------------------------------------------------
Case 1093
     'Detener Reproduccion MIDI-IN (teclado) por  MIDI-OUT. (test de Input)
     'cierro port de entrada solamente no los out que pueden ser de una pista con datos
     ''           abrirMIDIin=2
     For  i As Short =1 To 32
          If CheckBox_GetCheck( cbxgrab(i))= 1   Then
               cancel_callback(midiin(tocaparam(i).portin )) ' porque lso port fisicos empiezan desde cero
               listinAbierto( tocaparam(i).portin) = 0
               close_port (midiin(tocaparam(i).portin))
               teclado=0
               
          End If
     Next i
''cerramos el 1 del usuario sino se cerro
If listinAbierto( tocaparam(1).portin) > 0 Then
     cancel_callback(midiin(tocaparam(1).portin )) ' porque lso port fisicos empiezan desde cero
     listinAbierto( tocaparam(1).portin) = 0
     close_port (midiin(tocaparam(1).portin))
     teclado=0
EndIf


     '-----------------REPRODUTOR DE MEDIOS LO SINCRONIZAREMOS CON EL PLAY DE ROLL O CANCION O EJECUCION--
Case 1094
     ''agregar una funcion en rollutil.bas ? para llamar a rollmedia.exe?
     ''' o tratmos de agregar codigo por aca??
     
     Dim ppp As ZString  Ptr
     '   Dim As String ENTRADA="C:\mios\amrm.mp3"
     ''ppp=StrPtr(TitulosEj(1))
     threadmedia = threadCall  CTRL1094(TitulosEj(1))
     ''SetThreadPriority(threadmedia , 10 ) 'VV
     'SetFocus (hwndMEDIA)
     SetForegroundWindow(hwndMEDIA)
     '-----------------------------------------------------------------------
Case 1100 '<======== usar o no, marco de ventana de Roll
     '0 - the menu is active, the checkbox is not selected
     '1 - the menu item is unavailable, grayed out
     '2 - the menu item is unavailable (on Linux the same as under the number 1)
     '3 - Check the box
     usarmarcoOld=usarmarco
     usarmarco=GetStateMenu (hMessages,1100)
     Select Case usarmarco
     Case 0
          SetStateMenu(hMessages,1100,3)
          usarmarco= 3
     Case 3
          SetStateMenu(hMessages,1100,0)
          usarmarco=0
     End Select
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1101 ' marco o no marco par ainstancias
     '0 - the menu is active, the checkbox is not selected
     '1 - the menu item is unavailable, grayed out
     '2 - the menu item is unavailable (on Linux the same as under the number 1)
     '3 - Check the box
     usarmarcoOld=usarmarcoins
     usarmarcoins=GetStateMenu (hMessages,1101)
     Select Case usarmarcoins
     Case 0
          SetStateMenu(hMessages,1101,3)
          usarmarcoins=3
     Case 3
          SetStateMenu(hMessages,1101,0)
          usarmarcoins=0
     End Select
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1102
     usarAcordesIguales=1
     TipoFrac="igualdur"
     SetStateMenu(hmessages,1102,3)
     SetStateMenu(hmessages,1103,0)
     SetStateMenu(hmessages,1104,0)
     SetStateMenu(hmessages,1105,0)
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1103
     usarAcordesIguales=1
     TipoFrac="tododur"
     SetStateMenu(hmessages,1102,0)
     SetStateMenu(hmessages,1103,3)
     SetStateMenu(hmessages,1104,0)
     SetStateMenu(hmessages,1105,0)
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1104
     usarAcordesIguales=1
     TipoFrac="autodur"
     SetStateMenu(hmessages,1102,0)
     SetStateMenu(hmessages,1103,0)
     SetStateMenu(hmessages,1104,3)
     SetStateMenu(hmessages,1105,0)
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1105
     usarAcordesIguales=0
     SetStateMenu(hmessages,1102,0)
     SetStateMenu(hmessages,1103,0)
     SetStateMenu(hmessages,1104,0)
     SetStateMenu(hmessages,1105,3)
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1106 ' <======== escala de la secuencia, similar a la de instrumentos
     pasozona1=0
     selTipoEscala (tipoescala_num_ini)
  
''    StatusBarGadget(BARRA_DE_ESTADO, mensajeEstado)
     ' GRABADO EN grabaPos(1,1).inst = CUByte(tipoescala) ' 20-12-2021 - tipoescala en uso
     ' CUADNO QUEIRO UN CAMBIO PUEDO DEJAR UN ACOLUMNA VACIA Y PONER TODO ESTA INFO
     ' PERO DEBO INDICAR AL PROGRAM QUE SALTEE ESTA COLUMNA CREO CON TENER NOTA=181 Y DUR181
     ' PODRI AINDICAR ESO DEBO PROBARLO Y USAR LSO DEMAS CAMPOS PARA INTRODUCIR ALGUN  CAMBIO
     '''            Roll.trk(1,NA).vol= CUByte(tipoescala + 127) ' a partir de 128
     ''               Print #1,"Roll.trk(1,NA).vol ",Roll.trk(1,NA).vol
     ''               END
     ''               Track(ntk).trk(1,1).vol=CUByte(tipoescala + 127)
     ' grabar el track
     '' NOTA: LA VARIABLES DE ESCALA DE TODA LA SECUENCIA TIENEN SUBFIJOS _STR O _NUM
     '' LAS QUE SON PARA USO DE ESCLAS EN POSICIONES NO LO TIENEN
     '      Print #1,"tipo de escala seleccionado ", tipoescala_num_ini
     
     ' -------cadena de escala, construye dsde C hay que hacer las otras esclas
     ' C,D,E,F,G,A,B,Bb,Ab,Gb ver las debo pedir escala y 1er nota desde donde empieza uff
     '        Print #1,"armarescla desde 1106"
     cadenaes_inicial=""
     armarescala(cadenaes_inicial,tipoescala_num_ini, notaescala_num_ini,alteracion,1)
     tipoescala_inicial= escala(tipoescala_num_ini).nombre
  mensajeEstado="LAS NOTAS DE LA ESCALA NO DEBERIAN REPETIRSE, PARA ESO  DEBERIA USAR EL ENARMONICO, NO IMPLEMENTADO"
     ' --------------------------
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1107 ' <======== usamos sostenidos o bemoles ???
     pasozona1=0
     selNotaEscala (notaescala_num_ini)
     
     '       Print #1, "seleccion de Nota de la escala num  ",notaescala_num
     '       Print #1,"armarescla desde 1107"
     cadenaes_inicial=""
     armarescala(cadenaes_inicial,tipoescala_num_ini, notaescala_num_ini,alteracion,1)
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 11088 ' ajusta SIN ALTERACIONES 
     SetStateMenu(hmessages,1108,0)
     SetStateMenu(hmessages,1109,0)
     SetStateMenu(hmessages,11088,3)
     alteracion=""
Case 1108 '<======= alteraciones sotenidos 
     pasozona1=0
     alteracion="sos" ' grabado en grabaLim(1,1).pan  = CUByte(3)
     SetStateMenu(hmessages,1108,3)
     SetStateMenu(hmessages,1109,0)
     SetStateMenu(hmessages,11088,0)

     ' si hay nombre de archivo grabar sino no, HACE RESPALDO
     
     '''GrabarRoll()
     If intentos=0 Then
          LLAMA_GRABAR_ROLL("",intentos)
     End If
     Sleep 1000
     intentos=0
     '       Print #1,"armarescla desde 1108"
     cadenaes_inicial=""
     armarescala(cadenaes_inicial,tipoescala_num_ini, notaescala_num_ini,alteracion,1)
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     ' --------------------------
Case 1109 ' <======== alteraciones  bemoles
     pasozona1=0
     alteracion="bem" ' grabado en grabaLim(1,1).pan  = CUByte(2)
     SetStateMenu(hmessages,1108,0)
     SetStateMenu(hmessages,1109,3)
     SetStateMenu(hmessages,11088,0)
     '       Print #1,"armarescla desde 1109"
     cadenaes_inicial=""
     armarescala(cadenaes_inicial,tipoescala_num_ini, notaescala_num_ini,alteracion,1)
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1110 '' HABILITAR METRONOMO SIN AUDIO SOLO VISIBLE
     ''Const HABILITAR_PS_MICROSOFT=1
     ''Const APAGAR_PS_MICROSOFT=0
     ''PORT_MICROSOFT=0  ' NO HABILITADO
     audiometronomo=GetStateMenu(hmessages,1110)
     Select Case audiometronomo
     Case  3
          audiometronomo=0
          SetStateMenu(hmessages,1110,0)
     Case 0
          audiometronomo=3
          SetStateMenu(hmessages,1110,3)
     End Select
     

     '-----------------------------------------------------------------------
Case 1111 '<========== cambiode escala
     CTRL1111 ()
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------------------------------------
Case 1112 '<========= cambio de a escala Alternativa de la Principal
     CTRL1112()
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
     '-----------------------------------------
Case 1113 ' usar metronomo
     
     metronomo_si=GetStateMenu(hmessages,1113)
     Select Case metronomo_si
     Case  3
          metronomo_si=0
          SetStateMenu(hmessages,1113,0)
     Case 0
          metronomo_si=3
          SetStateMenu(hmessages,1113,3)
          
     End Select
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
Case 1114
     
     sonidopista_si=GetStateMenu(hmessages,1114)
     Select Case sonidopista_si
     Case  3
          sonidopista_si=0
          SetStateMenu(hmessages,1114,0)
     Case 0
          sonidopista_si=3
          SetStateMenu(hmessages,1114,3)
          
     End Select
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
     End If
Case 1115
     terminar_metronomo=1
     ThreadDetach(threadmetronomo)
     '-----------------
Case 1116
     BACKUP=SI
     '-----------------
Case 1117
     BACKUP=NO
     '-------------
Case 1118
     Print #1, "AL LLEGAR A Case 1118 ",BatchGraficoOCtrl
     BatchGraficoOCtrl=GetStateMenu(hmessages,1118)
     Print #1, "1118 AL OBTENER EL ESTADO Case 1118 ",BatchGraficoOCtrl
     Select Case BatchGraficoOCtrl
     Case  3
          BatchGraficoOCtrl=GRAFICO '0
          'Print #1,"1118 SELECCION DE GRAFICO 0"
          SetStateMenu(hmessages,1118,GRAFICO)
     Case 0
          BatchGraficoOCtrl=CONTROL '3
          'Print #1,"1118 SELECCION DE CONTROL 3"
          SetStateMenu(hmessages,1118,CONTROL)
          
     End Select
     'Print #1, "1118 AL CAMBIAR EL ESTADO POR  SELECT Case 1118 ",BatchGraficoOCtrl
     '---------------------------------------------------------------
Case 1119 ' HABILITAR POR SALIDA MICROSOFT HABILITAR_PS_MICROSOFT
     ''Const HABILITAR_PS_MICROSOFT=1
     ''Const APAGAR_PS_MICROSOFT=0
     ''PORT_MICROSOFT=0  ' NO HABILITADO
     PORT_MICROSOFT=GetStateMenu(hmessages,1119)
     Select Case PORT_MICROSOFT
     Case  3
          PORT_MICROSOFT=0
          SetStateMenu(hmessages,1119,0)
     Case 0
          PORT_MICROSOFT=3
          SetStateMenu(hmessages,1119,3)
     End Select

Case 1120 ' HABILITAR ACENTOS MANUALES PUESTOS POR EL USUARIO
'' SE DIBUJARA UNA V PARA INDICAR ACENTO SI ES FUERTE VF, VD DEBIL VS SEMIFUERTE
'' EN NUMEROS FUERTE -1, DEBIL -2 Y  SEMIFUERTE -3 COMO EN LA RUTINA PARA SER CONSISTENTE
''  SE INGRESARA AL PIE DE LA COLUMNA DONDE ESTA LA NOTA O ACORDE ENTRE 
'' OCTAVA Y OCTAVA DONDE TAMBIEN ESTAN LAS ESCALES AUXILIARES...F! ,D, S! O CON V
'' PODRIA SER UN SUBMENU DE ACORDE!!! QUE DIGA ACENTOS F,D,S 
If  ACENTO=NO Then
    ACENTO=SI
ElseIf ACENTO=SI Then
         ACENTO=NO
EndIf
 
Case 1130  '' PPQN
' PREGUNTAR ok Y GUARDARLO EN ROLLMUSIC.INI ..
Print #1,"ENTRA A 1130  23:19 01-12-2027 empezo a andar bien hay que veifircar.."
menuOldStr="[PPQN]"
Dim As Integer ppqnviejo=PPQN
Print #1,"VIE3JO PPQN ";ppqnviejo
Print #1,"archivo  PPQN ";PPQN_ARCHIVO
If PPQN_ARCHIVO <> ppqnviejo AND PPQN_ARCHIVO > 0 Then
   ppqnviejo=PPQN_ARCHIVO
  Print #1,"VIE3JO PPQN AJUSTADO ";ppqnviejo
EndIf

threadppqn=threadCall EntrarTeclado() '' ok
ThreadWait threadppqn
mensajeEstado="CantTicks=CantMin*PPQN*tiempoPatron " & Str(CantTicks) & ". Negra=" & Str(PPQN) & " ticks  tiempoPatron= " & Str(tiempoPatron) & " Cant minutos = " & Str(CantMin)+ " A MAYOR PPQN MAS PRESICION MAS CONSUMO DE MEORIA EN ROLLMUSIC"
 
Print #1,"NUEVO PPQN ";PPQN
LlenarDurXTick()
GuardarTablaPPQN(PPQN)
fileflush(-1)
Dim As float factor=PPQN/ppqnviejo
Dim As Integer tipoderoll '' de ejecuciones (1) o manual (0)
Print #1,"FACTOR  ", factor
If factor <> 1 And ROLLCARGADO= TRUE Then
   Print #1,"ENTRA A COMPRIMIR EXPANDIR "
fileflush(-1)
   If factor > 1 Then 
      ReDim TrackNuevo(1 To pmTk(ntk).MaxPos* factor, 1 To lim3) As poli
   Else '' queda igual
      ReDim TrackNuevo(1 To pmTk(ntk).MaxPos, 1 To lim3) As poli
   EndIf 
   Dim As Integer MaxPosnuevo=0   ''' salida
   detenerpantalla()   

   threadcmptrk = THREADCALL ComprimirExpandirTrack (ppqnviejo, PPQN, MaxPosnuevo, tipoderoll )
   threadwait threadcmptrk
fileflush(-1)
   If tipoderoll=0  Then '''manual conduraciones de notas
   Else
Print #1,"LLAMA A COMPRIMIR EXPANDIR DE EJECS"
fileflush(-1)
      ComprimirExpandirTrackEjec (ppqnviejo, PPQN, MaxPosnuevo )      
   EndIf
'' copiar TrackNuevo en el Track(0) o ntk
     Print #1,"MaxPosnuevo ";MaxPosnuevo
     If Maxposnuevo = -1 Then
        Exit Select
     EndIf
fileflush(-1)
'' TrackaRoll
pmTk(ntk).MaxPos=MaxPosnuevo
MaxPos=MaxPosnuevo
   TrackaRoll (Track(), ntk , Roll, "nada")
Print #1,"SALE trackaroll FIN  COMPRIMIR EXPANDIR "
fileflush(-1)
   arrancarpantalla()
   If tipoderoll =0 Then '' adaptamos la secuencia al ancho de pantalla
'' es el CTRL-home
Print #1,"ADAPTANDO ANCHO PANTALLA" 
      anchofig =ANCHO/MaxPos
      NroCol =  (MaxPos / anchofig ) + 4
      ANCHO3div4 = ANCHO * 3/4
      gap1= anchofig*6  ''' porque tanto??
      gap2= (914 * gap1) /1000 ' 74 default
      gap3= (519 * gap1) /1000 ' 42 default
   Else
      anchofig=anchofig + anchofig/10
      gap1= anchofig * 6 ' era porque tanto 20 '81 default
      gap1=gap1 - 1
      gap2= (914 * gap1) /1000 ' 74 default
      gap3= (519 * gap1) /1000 ' 42 default
                             
      NroCol =  (ANCHO / anchofig ) + 4
                              
      lockfont=1
      nanchofig=anchofig
     ANCHO3div4 = ANCHO *3 / 4

   EndIf
EndIf
 '--------------------------------------------------------------
Case 1131
Print #1,"ENTRA A 1131  02-12-2026 "
menuOldStr="[SALTOS_BARRIDO]"
Dim As Integer saltosviejo=SALTOS_BARRIDO
Print #1,"VIE3JO SALTOS_BARRIDO ";saltosviejo

threadppqn=threadCall EntrarTeclado() '' ok
ThreadWait threadppqn
mensajeEstado="SALTOS_BARRIDO " + Str(SALTOS_BARRIDO) 


    
 '--------------------------------------------------------------
Case 1200 'Seleccionar  Puertos MIDI-IN SOLO PARA PORTS DE EJECUCION POR AHORA
     ' seleccion de portin , 2:portin. ntkp:salida
     ' ->  npi: numero port entrada DIFERENCIA PARA ABAJO
     ' portsin es la cantidad de ports que hay de entrada
     ' seleccionamos un port de entrada para cada track de ejecucion
     ' como pensamos por ahora que hay un solo usuario ejecutando ese port se usara para todos
     ' los tracks pero probarmos usar distintos solo que no tengo 2 port sanos para probar en este momento
     ' el port de la tarjeta no anda y estoy entrando por USB midi cable
     ' portin  'GLOBAL ULTIMO PUERTO IN SELECCIONADO, por omision el cero
     ' si solo hay ejecuciones ...
     ' 26-09-2024 ..probaremos port virtuales para grabar
     '  desde otra aplicacion
     CTRL1200 (hmessages) 'check eliminado
     ' queda la duda de si debo abrir y cerar puertos midi-in
     
Case 1201 'Abrir      Puertos MIDI-IN 'es 1092
     listinAbierto(npi)=1
Case 1202'Cerrar    Puertos MIDI-IN
     
     '''           Case 1203 'DesTruir Puertos MIDI-IN
     
Case 1204 'Seleccionar      Puertos MIDI-OUT PARA EJECUCIONES
     ' seleccion de portout , 1:portout. ntkp:salida
     ' ->  npo: numero port salida
     ' portsin es la cantidad de ports que hay de entrada
     CTRL1204 (hmessages )
     
     
Case 1205'Abrir      Puertos MIDI-OUT EJECUCIONES
     '------------ABRIR PORT DE SALIDA ---<<<<< EJECUCIONES
     
     CTRL1205 ()
     
     
     '-------------------------------
     
Case 1206 'Cerrar    Puertos MIDI-OUT de ejecucion play por el usuario
     CTRL1206()
     
Case 1207 ' CONVERTIR EJECS SELECCIONADA EN TRK en desarrollo para ticks
     Dim As Integer pis=0
''''CerrarGraficodesdeCtrl =1
     CTRL1207(pis)
''''CerrarGraficodesdeCtrl=0 
     grabariniciotxt(NombreCancion, EJECUCION)
Case 1208
     ' buscamos cuales estan seleccionadas en boton check de escuchar pista la primera
''''CerrarGraficodesdeCtrl =1
     CTRL1208( )
''''CerrarGraficodesdeCtrl=0 
     grabariniciotxt(NombreCancion, EJECUCION)
     
     '------------------------------------------------------------------
Case 1209 ' PANEO DE UNA PISTA EJEC
     If abrirRollCargaMidi=2 Then
          SetForegroundWindow(hwnd)
          Sleep 2
     End If
     menuOldStr="[PANEJEC]"
     threadpan=threadCall EntrarTeclado()
     '''ThreadWait threadpan
     
     Print #1,"///----SEL 1209 pan Globalpan ",Globalpan
     '''Paneo (GlobalPan,pmTk(ntk).canalsalida,pmTk(ntk).portout)
Case 1210 ' REVERVERACION DE UNA PISTA EJEC
     menuOldStr="[ECOEJEC]"
     threadeco=threadCall EntrarTeclado()
     '''ThreadWait threadeco
     Print #1,"///----SEL 1210 ECO GlobalECO ",Globaleco
     
Case 1211 ' CORO /CHORUS
     menuOldStr="[COROEJEC]"
     threadpan=threadCall EntrarTeclado()
     '''ThreadWait threadpan
     
     Print #1,"///----SEL 1211 CORO Globalcoro ",Globalcoro
Case 1216 ' GRABAR VARIAS PISTAS MIDI-IN UNA PISTA POR CANAL DE ENTRADA
' abrir un midi-in ...con callback
' es para grabar midi-in de un teclado externo reproduciendo una o mas pistas 
' o una aplicacion conectada por cable interno como loopMidi 
''ANTES BLOQUEA messageCallBack(3)=127 ??? se aplica a esto??
' cada nota y parametro de control tiene su canal ademas de sus valores comunes
' en ese caso enviamos cada canal a una pista diferente.
' preguntar al usuario cuantos canales hay? 
' poner como nombre de la pista en numero de canal CANAL01,CANAL02 ETC
' asi el usuario sabra cual es y ajustara el instrumento y le pondra otro nombre
' creo que un solo vector como hasta ahora es suficiente porque cada nota tiene
' su canal y port de salida ergo simplemente en el mismo callback u otro
' barajamos por canal las notas y listo. Para no tocar lo que ya existe creamos otro
' callback,,,especializado den barajar por canal 

   CTRL1216 ()
'------------------------------------------------------------------
Case 1230 ' ENTRENAMIENTO OIDO Y VOZ
      
     threadSndPuro-=ThreadCall CTRL1230 ()
'ESTA LLAMADA BORRA LOS COLORES DE LAS PISTAS NO SE PORQUE PERO BUENO A PINTAR DE NUEVO
     SetGadgetColor(PISTASROLL,CInt("&HC0C0C0"),0,1) 
     SetGadgetColor(BOTON_SELECCION_PISTA_ROLL,cint("&HC0C0C0"),0,1)
   SetGadgetColor(CHECK_GRABAR_EJECUCION,cint("&HC0C0C0"),0,1)
   SetGadgetColor(PISTASEJECUCIONES ,cint("&HC0C0C0"),0,1) 
   MenuBackColor(hMessages,&hC0C0C0,1) ''AGREGUE TODO POR LAS DUDAS
     '-------------------------------------------------------------------
Case 1231 '' intervalos
     threadIntervalo=ThreadCall CTRL1231 ()

     '-------------------------------------------------------------------
Case 1240 '' RITMOS CON FIGURAS
     threadIntervalo=ThreadCall CTRL1240 ()

     '-------------------------------------------------------------------

Case 2000
     
     MessBox ("", acercade)
     
     '-----------------------------------------------------------------------
Case 2001 ' cuadros ayuda tempo, figuras duracion, volumen
     threadVel = ThreadCall CuadroVel ()
     threadDetach threadVel
Case 2002 ' cuadros ayuda tempo, figuras duracion, volumen
     threadDur = ThreadCall  CuadroDur ()
     threadDetach threadDur
Case 2003 ' cuadros ayuda tempo, figuras duracion, volumen
     threadVol = ThreadCall  CuadroVol ()
     threadDetach threadVol
Case 2004 ' cuadros ayuda tempo, figuras duracion, volumen
     Shell ("start notepad " + ROLLDIR + "recur\TECLAS_RAPIDAS.txt")
     'threadKey = ThreadCall  CuadroKey ()
     'threadDetach threadKey
     
     '' SetForegroundWindow(hwnd)
Case 2005 ' cuadro percusion
     threadPer = ThreadCall  CuadroPer ()
     threadDetach threadPer
Case 2006 ' Relacion Visual TEclado Octavas Rollmusic y pentagrama
     threadPen = ThreadCall  CuadroPenta ()
     threadDetach threadPen


     
     '-----------------------------------------------------------------------
     
Case 2500 ' abrir un midi-in ...con callback
     'Reproducir MIDI-IN (teclado) por  MIDI-OUT. Abre Puerto MIDI-IN
     ' para Roll no depende del numero de pista de ejecucion,sino del portin solamente,,,
     ' es para tocar en un teclado midi y poder escuchar o grabar
     'Reproducir MIDI-IN (teclado) por  MIDI-OUT. Abre Puerto MIDI-IN
     GrabarPenta=0
     CTRL2500 ()
     
     '----------------------------------------------------
Case 2501
     'Detener Reproduccion MIDI-IN (teclado) por  MIDI-OUT. (test de Input)
     'cierro port de entrada solamente no los out que pueden ser de una pista con datos
     ''           abrirMIDIin=2
     For  i As Short =1 To 32
          If CheckBox_GetCheck( cbxnum(i))= 1   Then
               cancel_callback(midiin(pmTk(i).portin )) ' porque lso port fisicos empiezan desde cero
               listinAbierto( pmTk(i).portin) = 0
               close_port (midiin(pmTk(i).portin))
               teclado=0
               
          End If
     Next i
     
     ' ---------------------------------------------
Case 2502 'Seleccionar  Puertos MIDI-IN PARA ROLL
     GrabarPenta=0
     CTRL2502 (hmessages)
     ' ---------------------------------------------
Case 2504 'Seleccionar  Puertos MIDI-OUT PARA ROLL
     GrabarPenta=0
     CTRL2504 ()
     ' ---------------------------------------------
Case 2505 'Abrir   Puertos MIDI-OUT PARA ROLL
     GrabarPenta=0
     CTRL2505 ()
     
     ' ---------------------------------------------
Case 2506 'Cerrar   Puertos MIDI-OUT PARA ROLL
     CTRL2506 ()
     
End Select