'ROLLCTRLGUI... GUI DE VENTANA DE CONTROL

Static Shared As HMENU hMessages,MenName1,MenName2,MenName3,MenName4,MenName5,MenName6,MenName7,MenName8,MenName9,MenName10
Static Shared As HMENU MenName31,MenName32,MenName18,MenName19,MenName20,MenName21,MenName30

If instancia < ARG3_TITU And ubirtk=0 And ubiroll=0 And menuabierto=0 Then ' rollmusic CON control
     menuabierto=1 ' evita apertura de mas de un menu
     instancia=ARG0_EN_LINEA
     If (BatchGraficoOCtrl=3 Or BatchGraficoOCtrl=4 Or BatchGraficoOCtrl=5 ) And ubiejec=0 Then
          ' MUESTO UN ONLINE REDUCIDO PARA SOLO TOCAR
''Print #1, "ENTRA POR EL MOV8 ?"
          hwndC = OpenWindow("RollMusic Ctrl V "+ nroversion,10,10,ANCHO/6,ALTO/12, _
          WS_OVERLAPPED Or WS_VISIBLE Or WS_CAPTION OR WS_SYSMENU OR WS_MINIMIZEBOX _
          Or WS_CLIPCHILDREN)
          '-----------------------------------------------------------
        '' ESTOS CONTROLES NO PUEDEN HACE FUNCIONAR EL LOOP DEL REPRODUCTOR DE MEDIA
        If ubimedia = 0 Then  
           Var IMGP=Load_image(ROLLDIR+"recur\Parar.bmp")
           Var IMGE=Load_image(ROLLDIR+"recur\Ejec.bmp")
           Var IMGC=Load_image(ROLLDIR+"recur\Cargar.bmp")
           GroupGadget( GRUPO_BTNS_MANUAL,55,0,113,40,"") 'play cancion
           GadgetToolTip(GRUPO_BTNS_MANUAL,"Cargar, Detener , Ejecutar  ")
          
           ButtonImageGadget(BTN_ROLL_CARGAR, 60,12,25,25,IMGC, FB_BS_PUSHLIKE or BS_BITMAP  )
           GadgetToolTip(BTN_ROLL_CARGAR,"Cargar un Archivo Roll (Sin cancion cargada)")
          
           
           ButtonImageGadget(BTN_ROLL_PARAR, 100,12,25,25,IMGP, FB_BS_PUSHLIKE or BS_BITMAP  )
           GadgetToolTip(BTN_ROLL_PARAR,"DETENER ejecucion Roll ")
           
           ButtonImageGadget(BTN_ROLL_EJECUTAR, 140,12,25,25,IMGE, FB_BS_PUSHLIKE or BS_BITMAP  )
           GadgetToolTip(BTN_ROLL_EJECUTAR,"EJECUTAR Roll ")
        EndIf
          GoTo FINALGUI
          '-------------------------------------------------------------
          
     Else
            Print #1, "SE FUE POR EL ELSE =?"
          hwndC = OpenWindow("RollMusic Ctrl V "+ nroversion,10,10,ANCHOSYSTEM*0.91 ,ALTOSYSTEM*0.91, _
          WS_OVERLAPPEDWINDOW Or WS_VISIBLE ,  WS_EX_ACCEPTFILES   )
     End If
     ' cancela  AddKeyboardShortcut(hwndC,FCONTROL,VK_A,1006) 'CTRL+A ABRIR PISTAS cancion
     'cancela  AddKeyboardShortcut(hwndC,FCONTROL,VK_E,1016) 'CTRL+E ABRIR PISTAS ejecucion
     ''' ------TIPS AYUDA EN LA BARRA DE ESTADO

     BRUSH = WindowBackgroundImage(hwndC,bitmap,1)
     ''LBS_EXTENDEDSEL seleccion extendida por ahora no va
     ''LBS_NOINTEGRALHEIGHT
     ''LBS_DISABLENOSCROLL
     ''LBS_NOTIFY
     '' LBS_MULTIPLESEL
     
     hwndListBox= ListBoxGadget(PISTASROLL,80,40,290,685,LBS_NOINTEGRALHEIGHT Or LBS_DISABLENOSCROLL or  WS_VSCROLL Or WS_HSCROLL Or LBS_WANTKEYBOARDINPUT Or  LBS_SORT  Or LBS_NOTIFY Or LBS_HASSTRINGS)
     
     DisableGadget(PISTASROLL,0)
     
     GadgetToolTip(PISTASROLL,"Pistas de Cancion con Tracks manuales cargados desde un archivo o creados en una " _
     "cancion o convertidos e importados desde ejecucion real midi.Nota: NO USAR TAB DURANTE UN PLAY SI MEZCLA " _
     "EJECUCIONES DE TECLADO CONVERTIDA A TRACK, CON MANUALES, SE CONGELARA EL PLAY POR AHORA" )
     SetGadgetFont(PISTASROLL,CINT(LoadFont("consolas bold",13)))
     
     ' botton todo o nada , sonido o mudo para todas las pistas
     ButtonGadget(BOTON_SELECCION_PISTA_ROLL, 60,20,20,20,"S")
     SendMessage(GadgetID(PISTASROLL),LB_SETHORIZONTALEXTENT,450,0) ' width scroll = 430 pixels
     GadgetToolTip(BOTON_SELECCION_PISTA_ROLL,"Seleccion de Pista Roll de una camcion, para reproduccion o cambio parametros")
     ' TextGadget(4,250,10,240,20,, SS_SIMPLE  )
     ' 04-02-2023
     
     SetGadgetColor(PISTASROLL,CInt("&HC0C0C0"),0,1) ''porque la comente? recordar,,,,afectavaba a los items?
     SetGadgetColor(BOTON_SELECCION_PISTA_ROLL,cint("&HC0C0C0"),0,1)
     ' check para encender o apagar, sonido de salida de c/pista
     cbxnum(1) =  CheckBox_New( 60 ,  40, 20, 20, "",, hwndc)
     cbxnum(2) =  CheckBox_New( 60 ,  60, 20, 20, "",, hwndc)
     cbxnum(3) =  CheckBox_New( 60 ,  80, 20, 20, "",, hwndc)
     cbxnum(4) =  CheckBox_New( 60 , 100, 20, 20, "",, hwndc)
     cbxnum(5) =  CheckBox_New( 60 , 120, 20, 20, "",, hwndc)
     cbxnum(6) =  CheckBox_New( 60 , 140, 20, 20, "",, hwndc)
     cbxnum(7) =  CheckBox_New( 60 , 160, 20, 20, "",, hwndc)
     cbxnum(8) =  CheckBox_New( 60 , 180, 20, 20, "",, hwndc)
     cbxnum(9) =  CheckBox_New( 60 , 200, 20, 20, "",, hwndc)
     cbxnum(10) = CheckBox_New( 60 , 220, 20, 20, "",, hwndc)
     cbxnum(11) = CheckBox_New( 60 , 240, 20, 20, "",, hwndc)
     cbxnum(12) = CheckBox_New( 60 , 260, 20, 20, "",, hwndc)
     cbxnum(13) = CheckBox_New( 60 , 280, 20, 20, "",, hwndc)
     cbxnum(14) = CheckBox_New( 60 , 300, 20, 20, "",, hwndc)
     cbxnum(15) = CheckBox_New( 60 , 320, 20, 20, "",, hwndc)
     cbxnum(16) = CheckBox_New( 60 , 340, 20, 20, "",, hwndc)
     cbxnum(17) = CheckBox_New( 60 , 360, 20, 20, "",, hwndc)
     cbxnum(18) = CheckBox_New( 60 , 380, 20, 20, "",, hwndc)
     cbxnum(19) = CheckBox_New( 60 , 400, 20, 20, "",, hwndc)
     cbxnum(20) = CheckBox_New( 60 , 420, 20, 20, "",, hwndc)
     cbxnum(21) = CheckBox_New( 60 , 440, 20, 20, "",, hwndc)
     cbxnum(22) = CheckBox_New( 60 , 460, 20, 20, "",, hwndc)
     cbxnum(23) = CheckBox_New( 60 , 480, 20, 20, "",, hwndc)
     cbxnum(24) = CheckBox_New( 60 , 500, 20, 20, "",, hwndc)
     cbxnum(25) = CheckBox_New( 60 , 520, 20, 20, "",, hwndc)
     cbxnum(26) = CheckBox_New( 60 , 540, 20, 20, "",, hwndc)
     cbxnum(27) = CheckBox_New( 60 , 560, 20, 20, "",, hwndc)
     cbxnum(28) = CheckBox_New( 60 , 580, 20, 20, "",, hwndc)
     cbxnum(29) = CheckBox_New( 60 , 600, 20, 20, "",, hwndc)
     cbxnum(30) = CheckBox_New( 60 , 620, 20, 20, "",, hwndc)
     cbxnum(31) = CheckBox_New( 60 , 640, 20, 20, "",, hwndc)
     cbxnum(32) = CheckBox_New( 60 , 660, 20, 20, "",, hwndc)
     
     ' CHECK PARA TOCAR UNA PISTA FUERA DEL CONTROL TOTAL DE CANCION
     ' check para encender o apagar, sonido de salida de c/pista
     ' al cargar una cancion luego de cargar las pistas buscara si hay pistas solitarias
     ' cargara su nombre en la lsita de cancion ser aotra rtk pondrra un check en cbxsolo
     ' pero se tocara independientemente con playall como pista aparte, podria ahcer
     ' su propia lista de pistas solitarias que tengan loops..hago una 3er alista o las
     ' pongo en la 1er lista? creo merece una lista nueva NO porque con TAB la querre seguir editando
     ' y sera una pista mas de cancion pero que se toca aparte y la cancion playCancion en su barrido
     ' la saltara como si no existiera !! es lo mejor creo por ahora
     cbxsolo(1) =  CheckBox_New( 40 ,  40, 20, 20, "",, hwndc)
     cbxsolo(2) =  CheckBox_New( 40 ,  60, 20, 20, "",, hwndc)
     cbxsolo(3) =  CheckBox_New( 40 ,  80, 20, 20, "",, hwndc)
     cbxsolo(4) =  CheckBox_New( 40 , 100, 20, 20, "",, hwndc)
     cbxsolo(5) =  CheckBox_New( 40 , 120, 20, 20, "",, hwndc)
     cbxsolo(6) =  CheckBox_New( 40 , 140, 20, 20, "",, hwndc)
     cbxsolo(7) =  CheckBox_New( 40 , 160, 20, 20, "",, hwndc)
     cbxsolo(8) =  CheckBox_New( 40 , 180, 20, 20, "",, hwndc)
     cbxsolo(9) =  CheckBox_New( 40 , 200, 20, 20, "",, hwndc)
     cbxsolo(10) = CheckBox_New( 40 , 220, 20, 20, "",, hwndc)
     cbxsolo(11) = CheckBox_New( 40 , 240, 20, 20, "",, hwndc)
     cbxsolo(12) = CheckBox_New( 40 , 260, 20, 20, "",, hwndc)
     cbxsolo(13) = CheckBox_New( 40 , 280, 20, 20, "",, hwndc)
     cbxsolo(14) = CheckBox_New( 40 , 300, 20, 20, "",, hwndc)
     cbxsolo(15) = CheckBox_New( 40 , 320, 20, 20, "",, hwndc)
     cbxsolo(16) = CheckBox_New( 40 , 340, 20, 20, "",, hwndc)
     cbxsolo(17) = CheckBox_New( 40 , 360, 20, 20, "",, hwndc)
     cbxsolo(18) = CheckBox_New( 40 , 380, 20, 20, "",, hwndc)
     cbxsolo(19) = CheckBox_New( 40 , 400, 20, 20, "",, hwndc)
     cbxsolo(20) = CheckBox_New( 40 , 420, 20, 20, "",, hwndc)
     cbxsolo(21) = CheckBox_New( 40 , 440, 20, 20, "",, hwndc)
     cbxsolo(22) = CheckBox_New( 40 , 460, 20, 20, "",, hwndc)
     cbxsolo(23) = CheckBox_New( 40 , 480, 20, 20, "",, hwndc)
     cbxsolo(24) = CheckBox_New( 40 , 500, 20, 20, "",, hwndc)
     cbxsolo(25) = CheckBox_New( 40 , 520, 20, 20, "",, hwndc)
     cbxsolo(26) = CheckBox_New( 40 , 540, 20, 20, "",, hwndc)
     cbxsolo(27) = CheckBox_New( 40 , 560, 20, 20, "",, hwndc)
     cbxsolo(28) = CheckBox_New( 40 , 580, 20, 20, "",, hwndc)
     cbxsolo(29) = CheckBox_New( 40 , 600, 20, 20, "",, hwndc)
     cbxsolo(30) = CheckBox_New( 40 , 620, 20, 20, "",, hwndc)
     cbxsolo(31) = CheckBox_New( 40 , 640, 20, 20, "",, hwndc)
     cbxsolo(32) = CheckBox_New( 40 , 660, 20, 20, "",, hwndc)
     ' lo puedo probar ya chequear pistas para que se toquen con playcancion o playall!
     
     ' fast? http://www.forosdelweb.com/f69/archivos-ayuda-chm-con-visual-basic-6-0-a-801611/
     
     
     EventC=0
     
     '---------------------------LISTA DE EJECUCIONES------------
     hwndListEjec= ListBoxGadget(PISTASEJECUCIONES, 430,40,290,685,LBS_EXTENDEDSEL Or LBS_DISABLENOSCROLL  Or WS_VSCROLL Or WS_HSCROLL Or LBS_WANTKEYBOARDINPUT Or LBS_NOINTEGRALHEIGHT Or LBS_NOTIFY  )
     SendMessage(GadgetID(PISTASEJECUCIONES),LB_SETHORIZONTALEXTENT,450,0) ' width scroll = 430 pixels
     SetGadgetFont(PISTASEJECUCIONES,CINT(LoadFont("consolas bold",13)))
     GadgetToolTip(PISTASEJECUCIONES,"Pistas de cancion grabadas desde un teclado midi")
     SetGadgetColor(PISTASEJECUCIONES ,cint("&HC0C0C0"),0,1) ''porque lo comente ?? 30-5-2026
     ButtonGadget(BOTON_SELECCION_EJECUCION ,410,20,20,20,"S")
     SetGadgetColor(BOTON_SELECCION_EJECUCION ,cint("&HC0C0C0"),0,1)
     GadgetToolTip(BOTON_SELECCION_EJECUCION,"Seleccion de Pista para reproducir o cambiar parametros")
     
     
     
     ' BS_PUSHLIKE se hune el boton al seelccioanrlo
     ' CHECK PARA ESCUCHAR SONIDO de las ejecuciones desde teclado grabadas y para
     ' marcar pistas para modificar parametros sonido patch eco pan etc abrir ports etc
     cbxejec(1) =  CheckBox_New( 410 ,  40, 20, 20, "",, hwndC)
     cbxejec(2) =  CheckBox_New( 410 ,  60, 20, 20, "",, hwndC)
     cbxejec(3) =  CheckBox_New( 410 ,  80, 20, 20, "",, hwndC)
     cbxejec(4) =  CheckBox_New( 410 , 100, 20, 20, "",, hwndC)
     cbxejec(5) =  CheckBox_New( 410 , 120, 20, 20, "",, hwndC)
     cbxejec(6) =  CheckBox_New( 410 , 140, 20, 20, "",, hwndC)
     cbxejec(7) =  CheckBox_New( 410 , 160, 20, 20, "",, hwndC)
     cbxejec(8) =  CheckBox_New( 410 , 180, 20, 20, "",, hwndC)
     cbxejec(9) =  CheckBox_New( 410 , 200, 20, 20, "",, hwndC)
     cbxejec(10) = CheckBox_New( 410 , 220, 20, 20, "",, hwndC)
     cbxejec(11) = CheckBox_New( 410 , 240, 20, 20, "",, hwndC)
     cbxejec(12) = CheckBox_New( 410 , 260, 20, 20, "",, hwndC)
     cbxejec(13) = CheckBox_New( 410 , 280, 20, 20, "",, hwndC)
     cbxejec(14) = CheckBox_New( 410 , 300, 20, 20, "",, hwndC)
     cbxejec(15) = CheckBox_New( 410 , 320, 20, 20, "",, hwndC)
     cbxejec(16) = CheckBox_New( 410 , 340, 20, 20, "",, hwndC)
     cbxejec(17) = CheckBox_New( 410 , 360, 20, 20, "",, hwndc)
     cbxejec(18) = CheckBox_New( 410 , 380, 20, 20, "",, hwndc)
     cbxejec(19) = CheckBox_New( 410 , 400, 20, 20, "",, hwndc)
     cbxejec(20) = CheckBox_New( 410 , 420, 20, 20, "",, hwndc)
     cbxejec(21) = CheckBox_New( 410 , 440, 20, 20, "",, hwndc)
     cbxejec(22) = CheckBox_New( 410 , 460, 20, 20, "",, hwndc)
     cbxejec(23) = CheckBox_New( 410 , 480, 20, 20, "",, hwndc)
     cbxejec(24) = CheckBox_New( 410 , 500, 20, 20, "",, hwndc)
     cbxejec(25) = CheckBox_New( 410 , 520, 20, 20, "",, hwndc)
     cbxejec(26) = CheckBox_New( 410 , 540, 20, 20, "",, hwndc)
     cbxejec(27) = CheckBox_New( 410 , 560, 20, 20, "",, hwndc)
     cbxejec(28) = CheckBox_New( 410 , 580, 20, 20, "",, hwndc)
     cbxejec(29) = CheckBox_New( 410 , 600, 20, 20, "",, hwndc)
     cbxejec(30) = CheckBox_New( 410 , 620, 20, 20, "",, hwndc)
     cbxejec(31) = CheckBox_New( 410 , 640, 20, 20, "",, hwndc)
     cbxejec(32) = CheckBox_New( 410 , 660, 20, 20, "",, hwndc)
     '---------------------------------------------------------
     ' CHECK PARA GRABAR O SEA ARMA LA PISTA PARA RECIBIR DATOS MIDI-IN
     ButtonGadget(CHECK_GRABAR_EJECUCION,380,20,20,20,"G")
     SetGadgetColor(CHECK_GRABAR_EJECUCION,cint("&HC0C0C0"),0,1)
     GadgetToolTip(CHECK_GRABAR_EJECUCION,"Seleccion de Pista a grabar desde un teclado midi o loopmidi, pide un nombre")
     ' ButtonGadget(8,450,0,100,30,"PARAR",BS_RADIOBUTTON )
     ' ButtonGadget(9,580,0,120,30,"GRABAR",BS_RADIOBUTTON  )
     Var IMGP=Load_image(ROLLDIR+"recur\Parar.bmp")
     Var IMGG=Load_image(ROLLDIR+"recur\Grabar.bmp")
     Var IMGE=Load_image(ROLLDIR+"recur\Ejec.bmp")
     Var IMGC=Load_image(ROLLDIR+"recur\Cargar.bmp")
     Var IMGGM=Load_image(ROLLDIR+"recur\GrabarMultiPista.bmp")
     Var IMGPM=Load_image(ROLLDIR+"recur\PararMultiPista.bmp")     
     ' pistas de ejec MIDI-IN
     GroupGadget(GRUPO_BTNS_MIDI,445,0,153,40,"")
     
     ButtonImageGadget(BTN_MIDI_PARAR,450,12,25,25,IMGP, FB_BS_PUSHLIKE or BS_BITMAP  )
     GadgetToolTip(BTN_MIDI_PARAR,"DETENER ejecucion o grabacion midi")
     
     ButtonImageGadget(BTN_MIDI_EJECUTAR,490,12,25,25,IMGE, FB_BS_PUSHLIKE or BS_BITMAP  )
     GadgetToolTip(BTN_MIDI_EJECUTAR,"EJECUTAR Grabacion midi")
     
     ButtonImageGadget(BTN_MIDI_GRABAR,530,12,25,25,IMGG, FB_BS_PUSHLIKE or BS_BITMAP  )
     GadgetToolTip(BTN_MIDI_GRABAR,"GRABAR ejecucion midi")
     
     ButtonImageGadget(BTN_MIDI_CARGAR, 570,12,25,25,IMGC, FB_BS_PUSHLIKE or BS_BITMAP  )
     GadgetToolTip(BTN_MIDI_CARGAR,"Cargar un Archivo Ejec")
     
     
     ''''''''''''''''''''''''''''''''''TEXTOS
     TextGadget(TEXT_TOPE,620,12,95,20,"         ")
     StringGadget(LINEA_COMANDO,720,12,300,20,"ENTRE UN COMANDO PULSANDO INICIO ",ES_UPPERCASE,ES_LEFT )
     ButtonGadget(OK,1040,12,60,20,"INICIO")
     '----------GRABAR Y PARAR MIDI IN MULTIPISTAS
     GroupGadget(GRUPO_BTNS_MIDI_MULTI,720,27,74,40,"")
     ButtonImageGadget(BTN_MIDI_GRABAR_MULTIPISTA,725,40,25,25,IMGGM, FB_BS_PUSHLIKE or BS_BITMAP )
     GadgetToolTip(BTN_MIDI_GRABAR_MULTIPISTA," GRABAR MULTIPISTA MIDI IN. EN DESARROLLO")
     ButtonImageGadget(BTN_MIDI_PARAR_MULTIPISTA, 765,40,25,25,IMGPM, FB_BS_PUSHLIKE or BS_BITMAP )
     GadgetToolTip(BTN_MIDI_PARAR_MULTIPISTA,"DETENER GRABACION MIDI IN MULTIPISTA .EN DESARROLLO")
     '---------------------------------------------------
     ' pistas manuales  PARA CARGAR CANCION DESDE DIRECTORIO PISTAS ECHAS CON ROLL
     GroupGadget( GRUPO_BTNS_MANUAL,95,0,153,40,"") 'play cancion
     GadgetToolTip(GRUPO_BTNS_MANUAL,"DETENER Cancion, Ejecutar Cancion, No Funcional Todavia en Ticks:Grabar midi en Roll ")
     
     ButtonImageGadget(BTN_ROLL_PARAR, 100,12,25,25,IMGP, FB_BS_PUSHLIKE or BS_BITMAP  )
     GadgetToolTip(BTN_ROLL_PARAR,"DETENER ejecucion cancion o Grabacion midi sobre Roll")
     
     ButtonImageGadget(BTN_ROLL_EJECUTAR, 140,12,25,25,IMGE, FB_BS_PUSHLIKE or BS_BITMAP  )
     GadgetToolTip(BTN_ROLL_EJECUTAR,"EJECUTAR cancion de Tracks, o Grabacion midi Roll ")
     
     ButtonImageGadget(BTN_ROLL_GRABAR_MIDI, 180,12,25,25,IMGG, FB_BS_PUSHLIKE or BS_BITMAP  )
     GadgetToolTip(BTN_ROLL_GRABAR_MIDI,"No Funcional Todavia en Ticks:GRABAR midi en Roll")
     
     ButtonImageGadget(BTN_ROLL_CARGAR, 220,12,25,25,IMGC, FB_BS_PUSHLIKE or BS_BITMAP  )
     GadgetToolTip(BTN_ROLL_CARGAR,"Cargar un Archivo Roll (Sin cancion cargada)")
     
     ButtonGadget(BTN_PANIC, 320,8,50,25,"PANIC"  )
     GadgetToolTip(BTN_PANIC,"Boton Panico Resetea Notas y Cierra Puertos Salida")


     ButtonGadget(BTN_METRONOMO,370,690,40,40,"M")

     ButtonGadget(BTN_MAS,410,690,20,20,"+")
     SetGadgetFont(BTN_MAS,CINT(LoadFont("consolas bold",15)))
     GadgetToolTip(BTN_MAS,"Aumenta Velocidad metronomo")
     ButtonGadget(BTN_MENOS,410,710,20,20,"-")
     SetGadgetFont(BTN_MENOS,CINT(LoadFont("consolas bold",15)))
     GadgetToolTip(BTN_MENOS,"Disminute Velocidad metronomo")
     TEXTGADGET(TEXT_GADGET,370,730,40,20,"" )
     SetGadgetText (TEXT_GADGET,Str(tiempoPatron))
     SetGadgetFont(TEXT_GADGET,CINT(LoadFont("consolas bold",12)))
     
     GadgetToolTip(BTN_METRONOMO,"METRONOMO LIBRE ON/OFF")
     SetGadgetFont(BTN_METRONOMO,CINT(LoadFont("consolas bold",15)))
     
     '----mala idea------------------------------------
     ''If (BatchGraficoOCtrl=3 Or BatchGraficoOCtrl=4 Or BatchGraficoOCtrl=5 )And ubiejec=0 Then
     ''   GoTo FINALGUI
     ''EndIf
     '-------------------------------------------
     
     
     'rbparar = RadioButton_New( 450 , 10, 40, 20, "P",BS_LEFTTEXT , hwndC) '65
     'rbgrabar =RadioButton_New( 500 , 10, 40, 20, "G",, hwndC) ' 80
     
     
     
     
     
     ' checks para habilitar grabacion en una pista de MIDI-IN
     cbxgrab(1) =  CheckBox_New( 380 ,  40, 20, 20, "",, hwndC)
     cbxgrab(2) =  CheckBox_New( 380 ,  60, 20, 20, "",, hwndC)
     cbxgrab(3) =  CheckBox_New( 380 ,  80, 20, 20, "",, hwndC)
     cbxgrab(4) =  CheckBox_New( 380 , 100, 20, 20, "",, hwndC)
     cbxgrab(5) =  CheckBox_New( 380 , 120, 20, 20, "",, hwndC)
     cbxgrab(6) =  CheckBox_New( 380 , 140, 20, 20, "",, hwndC)
     cbxgrab(7) =  CheckBox_New( 380 , 160, 20, 20, "",, hwndC)
     cbxgrab(8) =  CheckBox_New( 380 , 180, 20, 20, "",, hwndC)
     cbxgrab(9) =  CheckBox_New( 380 , 200, 20, 20, "",, hwndC)
     cbxgrab(10) = CheckBox_New( 380 , 220, 20, 20, "",, hwndC)
     cbxgrab(11) = CheckBox_New( 380 , 240, 20, 20, "",, hwndC)
     cbxgrab(12) = CheckBox_New( 380 , 260, 20, 20, "",, hwndC)
     cbxgrab(13) = CheckBox_New( 380 , 280, 20, 20, "",, hwndC)
     cbxgrab(14) = CheckBox_New( 380 , 300, 20, 20, "",, hwndC)
     cbxgrab(15) = CheckBox_New( 380 , 320, 20, 20, "",, hwndC)
     cbxgrab(16) = CheckBox_New( 380 , 340, 20, 20, "",, hwndC)
     cbxgrab(17) = CheckBox_New( 380 , 360, 20, 20, "",, hwndc)
     cbxgrab(18) = CheckBox_New( 380 , 380, 20, 20, "",, hwndc)
     cbxgrab(19) = CheckBox_New( 380 , 400, 20, 20, "",, hwndc)
     cbxgrab(20) = CheckBox_New( 380 , 420, 20, 20, "",, hwndc)
     cbxgrab(21) = CheckBox_New( 380 , 440, 20, 20, "",, hwndc)
     cbxgrab(22) = CheckBox_New( 380 , 460, 20, 20, "",, hwndc)
     cbxgrab(23) = CheckBox_New( 380 , 480, 20, 20, "",, hwndc)
     cbxgrab(24) = CheckBox_New( 380 , 500, 20, 20, "",, hwndc)
     cbxgrab(25) = CheckBox_New( 380 , 520, 20, 20, "",, hwndc)
     cbxgrab(26) = CheckBox_New( 380 , 540, 20, 20, "",, hwndc)
     cbxgrab(27) = CheckBox_New( 380 , 560, 20, 20, "",, hwndc)
     cbxgrab(28) = CheckBox_New( 380 , 580, 20, 20, "",, hwndc)
     cbxgrab(29) = CheckBox_New( 380 , 600, 20, 20, "",, hwndc)
     cbxgrab(30) = CheckBox_New( 380 , 620, 20, 20, "",, hwndc)
     cbxgrab(31) = CheckBox_New( 380 , 640, 20, 20, "",, hwndc)
     cbxgrab(32) = CheckBox_New( 380 , 660, 20, 20, "",, hwndc)
     ''For T1 As Integer =1 To 32
     ''  SetBkColor(GetWindowDC(cbxgrab(t1)), RGB(0, 0, 0))
     ''Next T1
     ''Dim As HDC hdc = (HDC)(wParam)
     Dim As  RECT rc
     GetClientRect(cbxgrab(1), @rc)
     Dim As   HBRUSH brush = CreateSolidBrush(RGB(0, 255, 0))
     FillRect(cbxgrab(1), @rc, brush)
     ''        DeleteObject(brush); // Free the created brush: see note below!
     ''        return TRUE;
     '---------------------------------------------------------------------
     ' port de salida ,Volumen y Paneo para ejecuciones y tracks manuales...
     ' solo se da click en 'S' de sonido de la pista y luego uno de estos3 botones..
     ' se ajusta asi en una pista de track o ejecucion por vez el port de salida o
     ' midi-out...igual para volumen y paneo,si sequiereajustar mas de uno a la vez
     ' simplemente se da click en todos los deseados y elajuste sera el mismo en cada uno
     ' o sea S tiene doblefuncion desmutear odar sonido o ajustar alguno de los 3 parametros.
     ' parametros x, y, w,h
     ButtonGadget(BTN_EJEC_PORTSAL,410,730, 70, 20,"PortSal")
     ButtonGadget(BTN_EJEC_VOL,    480,730, 35, 20, "Vol")
     ButtonGadget(BTN_EJEC_PAN,    520,730, 35, 20,"Pan")
     ButtonGadget(BTN_EJEC_PATCH,  560,730, 50, 20,"Patch")
     ButtonGadget(BTN_EJEC_CANAL,  610,730, 50, 20,"Canal")
     ButtonGadget(BTN_EJEC_ECO,    670,730, 35, 20,"Eco")
     ButtonGadget(BTN_EJEC_CORO,   410,750, 45, 20,"Coro")
     
     '---------------------------LISTVIEW ROLL MANUALES
     ButtonGadget(BTN_ROLL_PORTSAL,60,730, 70, 20,"PortSal")
     ButtonGadget(BTN_ROLL_VOL,   130,730, 35, 20, "Vol")
     ButtonGadget(BTN_ROLL_PAN,   170,730, 35, 20,"Pan")
     ButtonGadget(BTN_ROLL_PATCH, 210,730, 50, 20,"Patch")
     ButtonGadget(BTN_ROLL_CANAL, 270,730, 50, 20,"Canal")
     ButtonGadget(BTN_ROLL_ECO,   330,730, 35, 20,"Eco")
     ButtonGadget(BTN_ROLL_CORO,  60 ,750, 45, 20,"Coro")
     
     TextGadget(TEXT_METRONOMO_RETARDO,108, 750,100,20,"Retraso M "+Str(retrasoMetronomo))
     GadgetToolTip(TEXT_METRONOMO_RETARDO,"Retraso del Inicio del Metronomo al ejecutar Cancion en mseg, Por Omision 330 mseg")
     ButtonGadget(BTN_MAS_RETARDO_M,210,750,20,20,"+")
     SetGadgetFont(BTN_MAS_RETARDO_M,CINT(LoadFont("consolas bold",15)))
     GadgetToolTip(BTN_MAS_RETARDO_M,"Aumenta Retraso de inicio metronomo")
     ButtonGadget(BTN_MENOS_RETARDO_M,230,750,20,20,"-")
     GadgetToolTip(BTN_MENOS_RETARDO_M,"Disminuye Retraso de inicio metronomo")
     SetGadgetFont(BTN_MENOS_RETARDO_M,CINT(LoadFont("consolas bold",15)))
     '' volumen metrono mo der izquierdo 4 controles +/- izq, +/- der
     ' hay que convertir de VolIzq=32767 a VolIzq100=100 y susajsutes
     'http://www.jasinskionline.com/WindowsApi/ref/w/waveoutsetvolume.html
     'retval = waveOutGetNumDevs()  ' get number of such devices de salida
     TextGadget   (TEXT_METRO_VOL_IZQ,270, 750,95,20,"VolM Izq "+ VolIzq100)
     GadgetToolTip(TEXT_METRO_VOL_IZQ,"Ajuste Volumen Metronomo Izquierdo Max=100") '32767
     SetGadgetFont(TEXT_METRO_VOL_IZQ,CINT(LoadFont("consolas bold",10)))
     TextGadget   (TEXT_METRO_VOL_DER,270, 770,95,20,"VolM Der "+ VolDer100)
     GadgetToolTip(TEXT_METRO_VOL_DER,"Ajuste Volumen Metronomo Derecho Max=100") '32767
     SetGadgetFont(TEXT_METRO_VOL_DER,CINT(LoadFont("consolas bold",10)))


     'StatusBarGadget(1,"StatusBarGadget")
     ''seguir con los botones +/-
     ButtonGadget (BTN_MAS_METRO_VOL_IZQ,370,750,20,20,"+")
     SetGadgetFont(BTN_MAS_METRO_VOL_IZQ,CINT(LoadFont("consolas bold",15)))
     GadgetToolTip(BTN_MAS_METRO_VOL_IZQ,"Aumenta Volumen metronomo Izq")
     ButtonGadget (BTN_MENOS_METRO_VOL_IZQ,391,750,20,20,"-")
     GadgetToolTip(BTN_MENOS_METRO_VOL_IZQ,"Disminuye Volumen metronomo Izq")
     SetGadgetFont(BTN_MENOS_METRO_VOL_IZQ,CINT(LoadFont("consolas bold",15)))
     
     ButtonGadget (BTN_MAS_METRO_VOL_DER,370,771,20,20,"+")
     SetGadgetFont(BTN_MAS_METRO_VOL_DER,CINT(LoadFont("consolas bold",15)))
     GadgetToolTip(BTN_MAS_METRO_VOL_DER,"Aumenta Volumen metronomo Der")
     ButtonGadget (BTN_MENOS_METRO_VOL_DER,391,771,20,20,"-")
     GadgetToolTip(BTN_MENOS_METRO_VOL_DER,"Disminuye Volumen metronomo Der")
     SetGadgetFont(BTN_MENOS_METRO_VOL_DER,CINT(LoadFont("consolas bold",15)))
     

     TextGadget   (TEXT_VOL_EJEC,270, 790,95,20,"Vol EJEC "+ VolEJEC127)
     GadgetToolTip(TEXT_VOL_EJEC,"Ajuste Volumen Ejecucion Sin Grabar Max=127") '32767
     SetGadgetFont(TEXT_VOL_EJEC,CINT(LoadFont("consolas bold",10)))

   ButtonGadget (BTN_MAS_VOL_EJEC,370,792,20,20,"+")
     SetGadgetFont(BTN_MAS_VOL_EJEC,CINT(LoadFont("consolas bold",15)))
     GadgetToolTip(BTN_MAS_VOL_EJEC,"Aumenta Volumen Ejecucion Sin grabar")
     ButtonGadget (BTN_MENOS_VOL_EJEC,391,792,20,20,"-")
     GadgetToolTip(BTN_MENOS_VOL_EJEC,"Disminuye Volumen Ejecucion Sin grabar")
     SetGadgetFont(BTN_MENOS_VOL_EJEC,CINT(LoadFont("consolas bold",15)))     
     
     '---------------------------------------------
     
     hMessages=Create_Menu()
     
     MenName1=MenuTitle (hMessages, "ARCHIVO")
     MenName2=MenuTitle (hMessages, "NUEVA CANCION")
     MenName3=MenuTitle (hMessages, "PISTAS MANUALES")
     MenName31=MenuTitle(hMessages,"Patrones")
     MenName4=MenuTitle (hMessages,"VER")
     MenName5=MenuTitle (hMessages,"TIEMPO Y COMPAS")
     MenName6=MenuTitle (hMessages,"REPRODUCIR")
     MenName7=MenuTitle (hMessages,"OPCIONES")
     MenName8=MenuTitle (hMessages,"PISTAS DE EJECUCION")
     MenName9=MenuTitle (hMessages,"ENTRENAR")
     MenName10=MenuTitle(hMessages,"INFO")
     '-----------------------------------------------------------
     '====================== MENU ARCHIVOS =======================
     '------------------------------------------------------------
     ''MenuItem(1005,MenName1, "Na.Cargar archivo de Cancion")
     MenName19=OpenSubmenu(MenName1,"1.0 FORMAS DE CARGAR CANCION")
     
     menuitem(10064,Menname19,"1.0 SIN ROLL GRAFICO=> CARGAR TODAS LAS PISTAS *.RTK *.EJEC Y OTRAS Y EN UN SOLO PASO")
     MenuItem(10061,MenName19,"2.0 SIN Roll Grafico=> CARGAR SOLO PISTAS *.RTK de Cancion con Pistas separados con Ventana de Control")
     MenuItem(1006,MenName19, "3.0 CON Roll Grafico=> CARGAR SOLO directorio de Cancion con Pistas separados con Ventana de Control ")
     Menubar(MenName1)
     MenuItem(10062,MenName19,"3.1 Abrir SOLO Roll Grafico dependiente de Control DESPUES DE  (2.0) o se cerro el grafico. ")
     MenuItem(10063,MenName19,"3.2 Externo:Abrir un Roll Grafico independiente de Control, DESPUES DE  (2.0) NO TENDRA NINGUN PARAMETRO")
     Menubar(MenName1)
     menuitem(1005,MenName1,"2.0 Cargar Solo un Roll sin Cancion y Con Grafico")
     MenuItem(1007,MenName1, "3.0 Grabar Cancion")
     'MenuItem(1008,MenName1, "Na.Grabar Cancion Como")
     'MenuItem(1009,MenName1, "Na.Exportar Cancion a midi")
     Menubar(MenName1)
     MenName20=OpenSubmenu(MenName1,"4.0) MANEJO DE PISTAS")
     MenuItem(1010,MenName20, "4.0 Cargar una Pista (rtk) externa en Cancion") 'OK
     MenuItem(1011,MenName20, "4.1 Grabar una Pista de la Cancion con modificaciones, carga pista si no hubiera cargada")
     MenuItem(1012,MenName20, "4.2 Copia una pista a otra  nueva en cancion") 'OK
     'MenuItem(1013,MenName1, "Na.Exportar Pista a midi")
     MenuItem(1014,MenName20, "4.3 Grabar una Pista rtk a roll TrackaRoll") 'OK
     MenuItem(10075,MenName20,"4.4 Cargar Pista (rtk o roll) en Roll aislado ") 'OK
     MenuItem(10076,MenName20,"4.5 RENOMBRAR una Pista en cancion")
     Menubar(MenName1)
     
     MenName18=OpenSubmenu(MenName1, "4.5 Cargar Pista/Cancion para Exportar a midi durante Reproduccion")
     MenuItem(1008,MenName18, "1-Cargar Pista en Roll Dependiente" )
     MenuItem(10081,MenName18,"2-Usar Cancion cargada en 2.0 " )
     
     MenuItem(1009,MenName1,  "4.5.1 Exportar a MIDI Pista/cancion de 4.5 ")
     Menubar(MenName1)
     MenuItem(10091,MenName1, "4.6 GRABA UNA PISTA ROLL DIRECTO A MIDI TIPO 0")
     MenuItem(10092,MenName1, "4.7 DESARROLLANDO CARGA ARCHIVO MIDI A RTK")
     MenuItem(10093,MenName1, "4.8 >Na< A DESARROLLAR CONVERTIR UN *.RTK CARGADO  A *.EJEC")
     
     
     Menubar(MenName1)
     MenuItem(1015,MenName1, "5.0 GRABAR PISTAS (ejec ) SELECCIONADAS EN  (G) DE EJECUCION MIDI-IN")
     MenuItem(1016,MenName1, "5.1 CARGAR TODAS LAS PISTAS (ejec) EN UN DIR")
     MenuItem(10165,MenName1,"5.1.5 CARGAR UNA SOLA PISTAS (ejec) ")
     
     MenuItem(1017,MenName1, "5.2 RENOMBRAR/BORRAR  UNA SOLA PISTA EJECUCION SELECCIONADA EN (S), (PONER BLANCO LA BORRA)")
     MenuItem(10171,MenName1, "5.2.1 BORRAR <TODAS> LAS PISTAS DE EJECUCION CARGADAS ")
     MenuItem(10181,MenName1,"5.3 Cargar txt plano midi generado por RollMusic")
     MenuItem(1018 ,MenName1,"5.4 Cargar txt plano midi externo, MUY INEXACTO")
     Menubar(MenName1)
     MenuItem(1019,MenName1, "    SALIR")
     '--------------------------------------------------------------------
     '======================= NUEVA CANCION ==============================
     '--------------------------------------------------------------------
     MenuItem(1020,MenName2, "1.0 Nombre o Título (fecha por omision), la cancion es un directorio")
     MenuItem(1021,MenName2, "2.0 Tiempo I=60 por omision")
     MenuItem(1022,MenName2, "- Ritmo 4/4 por omision Ver Menu Tiempo y Ritmo")
     MenuItem(1023,MenName2, "3.0 Duracion Estimada Min.(Por Omision 15 estimada)")
     'MenuItem(1024,MenName2, "Na.Crear Cancion en un solo archivo")
     MenuItem(1025,MenName2, "4.0 Crear con 1.0 un directorio de Cancion con Pistas separadas")
     'MenuItem(1026,MenName2, "Na.Ver Lista Tracks de la Cancion (Nombre y numero)")
     MenuItem(1027,MenName2, "5.0 Na.Modificar Nombre de Pistas de Cancion")
     ''-----------------------------------------------------------------
     ''===================== PISTAS  MANUALES ===============
     ''-------------------------------------------------------------
     MenuItem(1028,MenName3, " 1.0 Cambia Octavas, si rango es mayor al anterior, se borran datos  (0,1,2,3,4,5,6,7,8)")
     MenuItem(1029,MenName3, " 1.1 Na.Seleccion rango de 3 octava repetidas 2 veces ")
     MenuItem(1030,MenName3, " 1.2 Na.Octavas de Instrumetnos Estandares")
     'MenuItem(1031,MenName3, "Na.Seleccion Canal (futuro se repetira por comodidad...)")
     Menubar(MenName3)
     MenuItem(1040,MenName3, " 2.0 Cambia Instrumento por orden Alfabetico, ROLL y CANCION")
     ''MenuItem(1050,MenName3, " 2.1 Cambia Instrumento por orden Numérico" )
     Menubar(MenName3)
     MenuItem(1051,MenName3, " 3.1 Cambia PAN de una Pista Manual" )
     MenuItem(1052,MenName3, " 3.2 Cambia REVERVERACCION/ECO  de una Pista Manual " )
     MenuItem(1053,MenName3, " 3.3 Cambia CHORUS/CORO  de una Pista Manual" )
     Menubar(MenName3)
     MenuItem(1060,MenName3, " 6.0 Crear pista aislada, En Roll dependiente, con lo elegido y reemplaza la existente en la edicion")
     MenuItem(1061,MenName3, " 7.0 Crear Pista nueva en la Cancion en Edicion, Con lo elegido")
     Menubar(MenName3)
     MenuItem(1062,MenName3, " 8.0 Crear Instancia de RollMusic Sin Control alguno Con lo elegido")
     MenuItem(1063,MenName3, " 9.0 Generar melodias de 4 compasases algoritmo sencillo no parametrizado, Tambien se dispara en linea de comando")
     MenuItem(10631,MenName3, "10.0 Iniciar Metronomo Al Reproducir Cancion o Pista con 4 tics de cuenta", MF_UNCHECKED)
     MenuItem(10632,MenName3, "*** Mover Secuencia Der /Izq,1) Pulsar ALT-V, 2)  duracion de nota, 3) MoverDer IZq <=Solo informativo es manual en Grafico")     
     MenuItem(10632,MenName3, "*** Terminar cualquier accion. Pulsar la Tecla Q <=Solo informativo es manual en Grafico")     

     MenuItem(1064,MenName31, "Crear Patrones de Ejecuciones por Teclado",MF_POPUP )
     'MenName32=OpenSubmenu(MenName31, "Na/Crear Patrones de Ejecuciones por Teclado" )
     ' MenuItem(1065,MenName32,"Na/Nombre del Patron")
     ' MenuItem(1066,MenName32,"Na/Numero de Compases del Patron")
     'MenuItem(1066,MenName32,"Crear Secuencia de  Patrones insertados")
     '  MenuItem(1067,MenName31, "Na/Crear Patrones de Ediciones manuales")
     '  MenuItem(1068,MenName32,"Na/Habilitar Patrones",MF_UNCHECKED)
     
     
     MenuItem(1070,MenName4,"1.0 Escalas auxiliares ajustadas", MF_CHECKED)
     MenuItem(1071,MenName4,"2.0 Cifrado de Acordes", MF_CHECKED)
     MenuItem(1072,MenName4,"3.0 Separacion de Notas en pantalla de 1 en adelante  ")
     ''cancela MenuItem(1073,MenName4,"4.0 Superponer en Track actual de una CANCION las notas de otro Track con otro color ")
     Menubar(MenName4)
     'MenuItem(1072,MenName4,"Na/Parametros de un archivo Roll  ")
     'MenuItem(1073,MenName4,"Na/Parametros de un archivo Track ")
     'MenuItem(1074,MenName4,"Na/Parametros de Roll y Track(0) en memoria")
     'MenuItem(1075,MenName4,"Na/Parametros de Track(n) en memoria ")
     
     ' =================== TIEMPO Y RITMO ============
     MenuItem(1080,MenName5,"1.0 TEMPO, Por omision=60, Ejecucion Tick por omision=5,2mseg tresillo de semifusa para  Tempo=240")
     MenuItem(1081,MenName5,"2.0 Factor para Aumentar velocidad de ejecucion, No se graba en archivo 1,5 o 0,5 etc")
     'MenuItem(1083,MenName5,"Na. TEMPO insertar cambio de tempo")
     'MenuItem(1084,MenName5,"Na. TEMPO borrar cambio de tempo")
     'MenuItem(1085,MenName5,"Na. TEMPO ver marcas de cambio de tempo")
     'MenuItem(1086,MenName5,"Na. TEMPO ocultar marcas de tempo")
     'MenuItem(1087,MenName5,"Na. TEMPO incremento de tempo gradual alcanzado en N compases")
     menuitem (1088,Menname5,"3.0 COMPAS: 2=2/4, 3=3/4, 4=4/4, 52=(2+3)/8 ,53=(3+2)/8, 6=6/8, 7=7/8,9=9/8,12=12/8, por omision=4/4")
     /' futuro agregar limite menor de c/rango con opcion de incrementarlo hasta el tope
     d esu rango
     Negras por minuto      tempo
     40-43     Grave
     44-47     Largo
     48-51     Larghetto
     52-54     Adagio
     55-65     Andante
     66-69     Andantino
     70-95     Moderato
     96-112     Allegretto
     113-120     Allegro
     121-140     Vivace
     141-175     Presto
     176-208     Prestissimo
     '/
     
     ''====================MENU REPRODUCIR======================
     MenuItem(1090,MenName6 ,"1.0 Reproducir TODAS Las Pistas EXCEPTO los solos desde el principio o un intervalo seleccionado en el Roll Grafico")
     MenuItem(10901,MenName6,"1.1 Detener Reproducion 1.0   P")
     MenuItem(1091,MenName6,"2.0 Repeticiones marcadas en una sola pista en un INTERVALO en GRAFICO. cancion o pista ")
     MenuItem(10911,MenName6,"2.1 Borrar Repeticiones ")
     
     MenuItem(1092,MenName6,"3.0 Abre y Reproduce Puerto MIDI-IN Ejecucion teclado por MIDI-OUT, SIN GRABAR. {vol EJEJ}")
     MenuItem(1093,MenName6,"4.0 Cierra Puerto MIDI-IN Ejecucion.")
     MenuItem(1094,MenName6,"5.0 Abre Reproductor de Medios. *.mid, *.wav,*.mp3, m4a")

     '===================== OPCIONES MENU 7 ===========================
     MenuItem(1100,MenName7,"1.0 Usar MARCO de Ventana Para el Gráfico",MF_UNCHECKED)
     MenuItem(1101,MenName7,"2.0 Usar MARCO de Ventana en instancias Gráficas",MF_UNCHECKED)
     'Menubar(MenName7)
     'MenuItem(1102,MenName7,"Fracciona Acorde [Con <> Duraciones], notas similares en una pista (no hay silencios)",MF_UNCHECKED  )
     'MenuItem(1103,MenName7,"Fracciona NOTA o Acorde [CDD], agregando silencios en una pista ",MF_UNCHECKED  )
     'MenuItem(1104,MenName7,"Fracciona [CDD], notas automaticamente en una pista ",MF_CHECKED  )
     'MenuItem(1105,MenName7,"No Fraccionar, NO Usar Acordes iguales ", MF_UNCHECKED )
     Menubar(MenName7)
     MENUITEM(1106,MenName7,"3.0 Seleccionar TIPO DE ESCALA PRINCIPAL de la PISTA (Por omision Mayor)")
     MENUITEM(1107,MenName7,"4.0 Seleccionar NOTA DE LA ESCALA ESCALA PRINCIPAL DE LA PISTA (Por omision C )")
     MenuItem(1111,MenName7,"5.0 Insertar escala libre en la Posicion actual (Pasozona1)")
     MenuItem(1112,MenName7,"6.0 Insertar escala Alternativa de la Principal en la Posicion actual (Pasozona1)")
     Menubar(MenName7)
     MENUITEM(11088,MenName7,"   Trabajar SIN ALTERACIONES",MF_CHECKED )
     MENUITEM(1108,MenName7,"7.0 Trabajar con sostenidos (Por omision Sostenidos #)",MF_UNCHECKED )
     MENUITEM(1109,MenName7,"8.0 Trabajar con bemoles ",MF_UNCHECKED )

     Menubar(MenName7)
     MenuItem(1113,MenName7,"9.0 Usar metronomo para Tocar MIDI-IN",MF_CHECKED)
     MenuItem(1114,MenName7,"10.0 TOCAR 4 PULSOS DEL instrumento elegido en una pista de EJECUCIONES antes de grabar",MF_CHECKED)
     MenuItem(1115,MenName7,"11.0 Detener metronomo ")
     MenuItem(1116,MenName7,"12.0 BACKUP SI ")
     MenuItem(1117,MenName7,"13.0 BACKUP NO ")
     MenuItem(1118,MenName7,"14.0 ABRIR EN EXPLORADOR Archivos *.roll ó *.rtk con ventanita de CONTROL (Por Omision CON GRAFICO) ",MF_UNCHECKED)
     MenuItem(1119,MenName7,"15.0 HABILITAR PORT SALIDA MICROSOFT NO RECOMENDABLE, PERO SI NO HAY OTRA COSA ",MF_UNCHECKED)
     menuitem(1110,MenName7,"16.0 HABILITAR METRONOMO SIN AUDIO SOLO VISIBLE",MF_UNCHECKED) 
     menuitem(1120,MenName7,"17.0 HABILITAR ACENTOS MANUALES (SI NO SE SELECIONA SE INTENTRA UN ACENTO DE TIEMPOS BASICO )",MF_UNCHECKED)  
     menuitem(1130,MenName7,"18.0 TICKS POR NEGRA, POR OMISION 96, PARA INCLUIR QUINTILLO SE SUELE USAR 480  )",MF_UNCHECKED)
     menuitem(1131,MenName7,"19.0 CANTIDAD DE SALTOS DE BARRIDO DE PANTALLA GRAFICA, POR OMISION DIBUJA 1 SALTA 70")    
     ''chequedo abrira con GRAFICO y lo tocara.
     
     
     
    '==================== MENU EJECUCIONES O MIDI ================== 
     MenuItem(1200,MenName8,"1.0 Seleccion Puerto MIDI-IN Ejecucion")
     
     Menubar(MenName8)
     MenuItem(1204,MenName8,"2.0 Seleccion de Puerto MIDI-OUT Ejecucion")
     MenuItem(1205,MenName8,"3.0 Abrir  Puertos MIDI-OUT Ejecucion")
     MenuItem(1206,MenName8,"3.1 Cerrar Puertos MIDI-OUT Ejecucion")
     Menuitem(1207,MenName8,"5.0 Convertir una pista iluminada de ejecucion o archivo cargado de *.ejec a *.roll en memoria y lo cargue en un Roll Grafico que No debe estar abierto .")
     Menuitem(1208,MenName8,"5.1 Convertir todas las ejecuciones *.ejec seleccionadas para que toquen columna [S] a *.rtk y los grabe a disco")
     Menubar(MenName8)
     MenuItem(1209,MenName8, "6.1 Cambia PAN de una Pista EJEC" )
     MenuItem(1210,MenName8, "6.2 Cambia REVERVERACCION/ECO  de una Pista EJEC " )
     MenuItem(1211,MenName8, "6.3 Cambia CHORUS/CORO  de una Pista EJEC" )
     MenuItem(1216,MenName8, "7.0 Grabar MIDI-IN externo Por varios Canales, Creando Una Pista Por Canal(No habilitado en Desarrollo)" )


     '==============ENTRENAR ================================
     MenuItem(1230,MenName9, "1.0 Escuchar y Cantar Notas puras al Unisono, para entrenar el oido y la Voz")
     MenName21=OpenSubmenu(MenName9,"2.0 Entrenamiento con Metronomo y palmadas, durante los silencios siga el ritmo")
     menuitem (10881,Menname21," Cantidad de pulsos Con Sonido")
     menuitem (10882,Menname21," Cantidad de pulsos Sin Sonido" )
     menuitem (10884,Menname9,"3.0 Entrar una cadena pulsos donde 3 sera fuerte, 2 semi fuerte,1 normal y 0 silencio, en un archivo de texto")
     menuitem (10883,Menname9,"4.0 <RESET> de Cantidad de pulsos y/0 cadena pulsos")
     menuitem (1231 ,Menname9,"5.0 INTERVALOS ")
     menuitem (1240 ,Menname9,"6.0 RITMOS CON FIGURAS O,P,I,L,F,E,X,H Y SUS SILENCIOS ANTEPONIENDO S, LAS COMAS SEPARAN LOS SUBRAYYADOS UNEN (_)")
     
     MenuItem(2000,MenName10,"1.0 Acerca de")
     MenuItem(2001,MenName10,"2.0 Cuadro Ayuda TEMPO por nombres, Lento,adagio etc y control fino")
     MenuItem(2002,MenName10,"3.0 Cuadro de Figuras de duracion de notas")
     MenuItem(2003,MenName10,"4.0 Cuadro de valores de Volumen tipicos")
     MenuItem(2004,MenName10,"5.0 Cuadro de Teclas Rapidas, key stroke")
     MenuItem(2005,MenName10,"6.0 Cuadro de NOTAS Para canal 10 Percusion ")
     MenuItem(2006,MenName10,"7.0 Relacion Visual entre Teclado, Octavas de RollMusic y Pentagrama " )
  

     'MenuItem(2502,MenName30,"Seleccion Puerto MIDI-IN ROLL")
     'MenuItem(2504,MenName30,"Seleccion Puerto MIDI-OUT ROLL")
     'MenuItem(2505,MenName30,"Abrir  Puerto  MIDI-OUT ROLL")
     'MenuItem(2506,MenName30,"Cerrar Puertos MIDI-OUT ROLL")
     'Menubar(MenName30)
     'MenuItem(2500,MenName30,"Abre   Puerto MIDI-IN Sobre Roll")
     'MenuItem(2501,MenName30,"Cierra Puerto MIDI-IN Sobre Roll")
     If BatchGraficoOCtrl=6 Then
          Print #1,"pasamos a 3 con el 6 CONTROL ", CONTROL
          BatchGraficoOCtrl=3
          SetStateMenu(hmessages,1118,CONTROL)
     End If
     
     SetStateMenu(hmessages,1119,PORT_MICROSOFT)
     
     '  MenuBackColor NO FUNCIONA SOLO AL PRINCIPIO
     ' CASA  MENU QUEDA LIMITADO POR BARRAS DE COLOR EN ESTE CASO GRIS
     ' Y LAS LINEAS DE SEPARACION QUEDAN GRIS MAS GRUESAS
     ' LA PRIMERA VEZ QUE EJECUTADEJA TODO AZUL PERO DESPUES SE VA
     ' USA BGR, PARA CONVERTIR UN RGB SIMPLEMENTE
     ' CAMBIAMOS DE POSICION LA 1ER Y 3ER CIFRA HEX DEL RGB, debe ponerse en hexa
     MenuBackColor(hMessages,&hC0C0C0,1) ' GRIS DIFERENCIA
     '' MenuBackColor(hMessages,&h00AAAA,1) ''
     '' MenuBackColor(hMessages,&hEDC178,1) ''RGB CELESTE
     
     ' --MenuBackColor(hMessages,CInt("&hA56E3A"),1)
     ''OJO EL MENU "ROLLCTRLGUI.BI" ES REENTRANTE TODO ESTO SE EJECUTA
     '' COMO SI ESTUVIERA EN UN LOOP
     ' ERGO TODAS ESTAS CONDICIONES INICIALES SE REPITEN
     ' LAS PASAMOS A ROLLCONTROLGUI.BI
     ' default de FRACCIOANR autodur
     usarAcordesIguales=1
     TipoFrac="autodur"
     metronomo_si=3
     
     sonidopista_si=0 ' sonido por midi out si
     usarmarcoins=0
     usarmarco=0 'con marco
     If com_usarmarco =0 Then
          usarmarco=0 'valor por omision sin frame o marco de screenres
          ' el frame de screenres no permite cambiar tamaño ni cerrar con el grafico de Rollmusic
          ' es incomodo, y sin marco mover la ventana puede tener segun el caso alguna vibracion horizontal
          usarmarcoOld=0
     Else
          If com_usarmarco = 6 Then
               usarmarco=com_usarmarco
               usarmarcoOld=usarmarco
          End If
          If com_usarmarco = 4 Then
               usarmarcoins=com_usarmarco '04-10-2025
               Print #1,"//// recibido por logica usarmarcoins "; usarmarcoins
          End If
     End If
     ' condicion inicial para ver o no escalas auxiliares en el grafico
     Select Case nVerEscalasAuxiliares
     Case 0
          SetStateMenu(hMessages,1070,0)
     Case 3
          SetStateMenu(hMessages,1070,3)
     End Select
     
     ' condicion inicial para ver o no cifrado acorde  en el grafico
     Select Case nVerCifradoAcordes
     Case 0
          SetStateMenu(hMessages,1071,0)
     Case 3
          SetStateMenu(hMessages,1071,3)
     End Select

     ' al inicio por omision patrones deshabilitados
     SetStateMenu(hmessages,1064,0)
     SetStateMenu(hmessages,1065,0)
     SetStateMenu(hmessages,1066,1)
     ' AL INICIO DESHABILITADOS 2.1 Y .2.2 AUNQUE AL CLIQUEAR NO PASA NADA
     SetStateMenu(hmessages,10062,1)
     SetStateMenu(hmessages,10063,1)
     '' habilito grabar cancion punto 2) SetStateMenu(hmessages,1007,1)
     
     SetStateMenu(hmessages,1009,1)
     '' sin seleccionar portin y portout no se permite abrir midiin teclado
     
     '   Print #1,"deshabilita 1092 y 1093  al inicio >>>>>>>>>>>>>"
     ' HABILITAMOS PARA TOCAR SIN GRABAR TAMBIEN COMO AL PRICIPIO LO HACIAMOS
     ''    SetStateMenu(hmessages,1092,1)
     ''    SetStateMenu(hmessages,1093,1)
     
     SetStateMenu(hmessages,2500,1)
     SetStateMenu(hmessages,2501,1)
     ''SetStateMenu(hmessages,1050,1)
     ''SetStateMenu(hmessages,1007,1) ' por ahopra no funciona bien requiere mucho trabajpo
     SetStateMenu(hmessages,1007,0) ' TEST
     SetStateMenu(hmessages,1216,1) 
     SetStateMenu(hmessages,11088,3)
End If
FINALGUI: