#Include Once "crt/stdio.bi"

On  Error GoTo errorloopbas
''(c As cairo_t Ptr, ByRef nro As Integer, ByRef octava As Integer Ptr, InicioDeLectura As Integer)

Sub VerTrack  ( Track() As sec ,numtk As Integer)
     ' madar a pantalla un track particular sonbre el roll
     ' seleccionar un numtk de un dialogo, luego
     Dim As Integer i1,i2,i3,ultimaPianonota
     
     ReDim (RollAux.trk ) (1 To CantTicks, NB To NA ) ' 27-02 ÇÇÇ
     
     For i2 = 1 To pmTk(numtk).MaxPos
          For i1=1 To lim2 ' porque lim2 y no lim3??? porque solo las notas
               If Track(numtk).trk (i2,i1).nota > 0 and Track(numtk).trk(i2,i1 ).nota <=NA-13   Then '14-03-2022 na-13
                    PianoNota=Track(numtk).trk(i2,i1 ).nota
                    PianoNota= PianoNota + SumarnR (PianoNota) ' para 60 es 65
                    i3= PianoNota  ' JMG 4.3  65
                    RollAux.trk(i2,i3).nota = CUByte(12 -( i3 - (Int(i3/13))*13) )
                    RollAux.trk(i2,i3).dur  = Track(numtk).trk(i2,i1).dur
                    RollAux.trk(i2,i3).vol  = Track(numtk).trk(i2,i1).vol 'acava la vel origina de ejec
                    RollAux.trk(i2,i3).pan  = Track(numtk).trk(i2,i1).pan
                    RollAux.trk(i2,i3).pb   = Track(numtk).trk(i2,i1).pb
                    RollAux.trk(i2,i3).inst = Track(numtk).trk(i2,i1).nnn
                    RollAux.trk(i2,i3).onoff = Track(numtk).trk(i2,i1).onoff
                    If Track(numtk).trk (i2,i1).nota > 0 And Track(numtk).trk (i2,i1).onoff =2 Then
                         ultimaPianonota=i3
                    End If
               End If
          Next i1
          
          
          If i2=pmTk(numtk).MaxPos  then
               '    Print #1," ///maxpos-1, nota  ", i2, ultimaPianonota
               i3=ultimaPianonota
               RollAux.trk(i2,i3).dur  = 182
               RollAux.trk(i2,i3).nota =0
               RollAux.trk(i2,i3).vol  = 0
               RollAux.trk(i2,i3).pan  = 0
               RollAux.trk(i2,i3).pb   = 0
               RollAux.trk(i2,i3).inst = 0
               
          End If
     Next i2
     
End Sub
Sub creaPenta (c As cairo_t Ptr, Roll as inst )
     
     
     On Local Error Goto fail
     If  Parar_De_Dibujar=SI  Or terminar=TERMINAR_POR_ESCAPE  Then
          Exit Sub
     End If
     cairo_set_line_width(c, 1)
     ''Dim octava As Integer Ptr
     ''*po va desde hasta -1 hacia abajo
     '''Print #1,"creaPenta; *po , desde "; *po, desde
     indEscala=1 ' inicializamos la guiade escalas a la 1erwa
     Dim As String t2="",t3="",t4=""
     
     Dim As cairo_font_extents_t fe   '     font data
     Dim As cairo_text_extents_t te  '      text size
     Dim As Integer semitono,indf,indfa,indfb,k,indnota,verticalEnOctavaVacia,k1
     verticalEnOctavaVacia=12 + (hasta-2)*13 + estoyEnOctava - desde
     
     Dim As UByte code,repe
     Dim As Integer n,notac, aconro, grado,repeind,vg, lugarper=ANCHO*7/8
     repeind=12+(hasta-2)*13+hasta
     
     'Print #1,"creaPenta ajustado repeind ",repeind  98 para 4 a 8
     ' VERSION 3 DEBO FORMAR LA OCTAVACOMPLET 12 SONIDOS
     ' v4 ponemos maslineas de separacion par q toda duricon este en espacios
     ' hay que usar el font Goergia o culqueir con utf8 o seguir lo que dice
     'en usge http://www.non-gnu.org/guile-cairo/docs/html/Text.html
     ' sino ami me pasoque al poner una ñ las lineas desaparecen!
     '5.6-ok-encolumnado en vez de poner lso numero de las nots debo colocr las durciones
     ' ya me ubique en unaline ahoradebo recibirlso pulsos 1,2,3,4,5,6,7
     ' directmente o almcenarlos en otro vector....
     'if indice <= 0 then indice = 1
     'if indice >= 128 then indice = 128
     
     
     cairo_select_font_face (c, "Georgia", CAIRO_FONT_SLANT_NORMAL, CAIRO_FONT_WEIGHT_NORMAL)
     cairo_set_font_size (c, font)
     
     ' ======== NOTAS  =========
     ' cuando hago click en Edit el fondo cambia en main para edicion
     ' movidol loopde semitonos 11-05-2021
     'If COMEDIT = TRUE  and estoyEnOctava = nro  Then
     ' If octavaEdicion=estoyEnOctava Then
     '    cairo_set_source_rgba(c, 0, 1, 0.5, 1)
     ' Else
     '    cairo_set_source_rgba(c, 1, 1, 1, 1)
     ' EndIf
     'Else
     '
     ' cairo_set_source_rgba(c, 1, 1, 1, 1)
     'EndIf
     ' --preubas de encabezado donde pondremos mas informaicon y tal vez menues botoes etc
     ' nro numero octava
     Penta_y = BordeSupRoll + 14 * ( inc_Penta ) *( nro -1) 'nro esta en el for de barrepenta
     
     '--------------------------
     t=" ESCALA: "+ UCase(tipoescala_inicial) + " [" +cadenaes_inicial +"] "
     cairo_move_to(c, 0, BordeSupRoll - 6 * inc_Penta ) ' (hasta-6)*20* inc_Penta - inc_Penta)
     cairo_show_text(c, t)
     t= ""
     
     ' CAMBIOS FUTUROS FACILES: ubicar bien las posiciones de cada parametro con cairo_move tomar su argumento
     ' y colocar mas para cada parametro y luego si apreto click izquierdo aumento el valor
     ' si apreto click derecho lo disminuyo ,,o con la ruedita...Hace rlo mismo con el Pan
     ' de sonido para ubicar el sonido entre la derecha o izquierda,,,o
     ' PARA SABER SOBRE QUE CONTROL ESTOY HACE RUN CURSOSR PARA ESTA PARTE DE ARRIBA QUE PUEDA NAVEGAR
     ' ENTRE CONTROLES MODIFICABLES Y ESTAANDO UBICADO USAR RUEDITA O FLECHAS PARA CAMBIAR...
     
     cairo_move_to(c, 0, BordeSupRoll - 5 * inc_Penta ) 
     t=" CANAL MIDI: "+Str(canalx+1) ' para mostrar le sumo 1 pero se usa asi como viene 0 a 15
     cairo_show_text(c, t)
     t= ""
     cairo_move_to(c, 0, BordeSupRoll - 4 * inc_Penta ) 
     t=" I="+Str(tiempoPatron)
     cairo_show_text(c, t)
     t= ""
     cairo_move_to(c, 0, BordeSupRoll - 3 * inc_Penta ) 
     t= " Factor: "+ Str(FactortiempoPatron)
     cairo_show_text(c, t)
     t= ""
     cairo_move_to(c, 0, BordeSupRoll - 2 * inc_Penta ) 
     t= " Compas=" +TCompas
     cairo_show_text(c, t)
     t= ""
     cairo_move_to(c, 0, BordeSupRoll - 1 * inc_Penta ) 
     t= " MaxPos=" +Str(pmTk(ntk).MaxPos)
     cairo_show_text(c, t)
     t= ""

     '-------------------------------------
     
     ' t=" BordeSupRoll="+ Str(BordeSupRoll)
     '  cairo_move_to(c, 0, BordeSupRoll )
     '  cairo_show_text(c, t)
     '  t= ""
     '--------------------------
     ''===========/////////////////////ES LA 1ER LINEA DE CADA OCTAVA... y la ultima?
     cairo_move_to(c, 0, Penta_y )
     cairo_line_to(c, ANCHO - 1, Penta_y )
     
     ' posicion es el indice del vector Roll
     ' curpos es la posicion del cursor de 1 a NroCol que suma a posicion
     ' porque posicion esta congelada pero hacemos q recorremos Roll con el cursor,
     ' cuando estoy en lectura el scroll avanza o retrocede con flechas izq der...
     ' en ctrl-M modo cursor lo q se mueve es el cursor solo, el vector queda quieto
     ' la posicion del vector en donde se modifica seria en el rango
     ' posicion NroCol sumandole el offset del cursor de 1 a NroCol
     ' o sea indice vEctor en Ctrl-M = posicion + curpos pero eso sucede
     ' internanmente para mostrar congelamos posicion y comenzamos desde ahi
     ' todo proceso de modificacion debera tener en cuenta a curpos, pero no
     ' la vista por pantalla
     'If COMEDIT= TRUE Then
     'Dim As Integer delta
     'delta=NroCol
     
     ' posishow es el inicio fijo de la posicion en el vector desde donde se leen los datos para
     ' mostrarlos en pantalla y es fijo para cada barrido
     ' ic es para el barrido automatico de pantalla para mostrar el contenido del intervalo elegido
     ' para mostrar.
     ' curpos es para el usuario para moverse sobre el intervalo
     
     If  COMEDIT=ENTRADA_NOTAS  Then 'cursorVert=0 and comedit=true
          If posicion < NroCol*3/4  Then '04-02-2022
               posishow=  1 ''curpos ' decia 1
               ' valla tatlmente al inicio veremos si es aca jmgjmg
          Else
               posishow = posicion - NroCol/2 '04-02-2022
          End If
     Else
          If posicion=0 Then ' para TAB de track nuevo
               posishow=1
               posicion=1  ' 14-03-2022
          Else
               posishow = posicion
          End If
     End If
     
     
     lockhoriz=0 ' teclas der izquierda controles
     lockfont=0
     Dim As Integer lugar=0, sitio
     lugarOld=Penta_y

     ' |||||||||||| --------- FOR SEMITONO -------------------
     For semitono = 0 To 11
          If COMEDIT <> LECTURA  and estoyEnOctava = *po  Then ''+ 1  Then
               'COLORES DISTINTOS PARA CTRL-M CTRL-N
               If  OCTAVAFIJA=octavaEdicion Or OctavaEdicion=EstoyenOctava Then 'octavaEdicion=estoyEnOctava
                    If COMEDIT=ENTRADA_NOTAS Then ' edit normal ingreso nots nuevas
                         cairo_set_source_rgba(c, 0.3, 1, 0.60, 1) ' verde brillante
                    End If
                    If COMEDIT=MODIFICACION_INSERCION Then 'ctrl-m modificacion con X O MOUSE
                         cairo_set_source_rgba(c, 1, 0.8, 0.5, 1) 'rojo ?
                    End If
                    If COMEDIT=SOLO_MODIFICACION Then ' ctrl-n modificacion con nombre nota
                         cairo_set_source_rgba(c, 0.5, 0.8, 1, 1) 'celeste
                    End If
               Else
                    cairo_set_source_rgba(c, 1, 1, 1, 1)
               End If
          Else
               
               cairo_set_source_rgba(c, 1, 1, 1, 1)
          End If
' 24-08-2026 hacemos movible la guia de notas derecha izquierda pulsango flechas y may H o may G           
          If notaGuia=0 Then '5 feb 2025
               font= font - 2 ' achicamos notas guias
               cairo_set_font_size (c, font)
               If alteracion="" Then
                  If NotasGuiaSinAlteraciones(semitono) <> "  " Then
                    t = NotasGuiaSinAlteraciones(semitono) + Str(*po -1)
                  EndIf 
               Else            
                 If alteracion="bem" Then
                    t = NotasGuia2(semitono) + Str(*po -1)
                 Else
                    t = NotasGuia(semitono) + Str(*po -1)
                 End If
               EndIf   
               If semitono=6 And *po=6 Then
                    t = t  +"((" '' linea superior de pentagrama
               End If

               If semitono=11 And *po=6 Then
                    t = t  +"<]" '' DO central
               End If
               If semitono=7 And *po=5 Then
                    t = t  +"))" '' linea baja de pentagrama
               End If

               cairo_move_to(c, posicionNotasGuia, Penta_y + (semitono+1) * inc_Penta- 6)
               cairo_show_text(c, t)
               font= font + 2  'vuelve al valor anterior...
               cairo_set_font_size (c, font)
               
          End If
          If PerGuia=1 Then '' percusion 
               t=""
               vg=(semitono + 35 + 12 * (*po-3) )
               font= font - 2 ' achicamos notas guias
               cairo_set_font_size (c, font)
               If *po >= 3 And *po <= 8  And vg <= 81 And vg >=35 Then
                    t = GuiaPer (vg)
               End If
               If semitono=0 Then
                    cairo_move_to(c, lugarper, Penta_y - (semitono-1) * inc_Penta- 6)
               Else
                    cairo_move_to(c, lugarper, Penta_y - (semitono+1) * inc_Penta- 6)
               End If
               cairo_show_text(c, t)
               font= font + 2  'vuelve al valor anterior...
               cairo_set_font_size (c, font)
          End If
          t= ""
          ic=0 'indice para  dibujar las duraciones y notas en pantalla automatico
          
          ' no depende de las fle4chas es el barrido automatico de CreaPenta para mostrar
          ' lo que hay en este pedazo de secuencia, otra cosa es cursor que es voluntario
          ' para que el usuario se ubique en esos datos en el vector
          n=0:indf=0:indfa=0:indfb=0:indfaux=0
          
          ' ||||||||=============== FOR TICKS ========================>>>>>>>>>>>>>>>>
          For n = posishow To posishow + NroCol
               
               If posishow + NroCol > CantTicks Then
                    Exit For
               End If
               ' =======> deteccion escalas auxiliares y acordes
               '' Print #1, " 12 + (*po-1) * 13 " ; 12 + (*po-1) * 13
               '' Print #1, " *po , n "; *po, n
               
               If  NADACARGADO=TRUE  Then
                    indfa=0
                    indfb=0
                    ''indnota=0
               Else
                    If n <= pmTk(0).MaxPos Then ''' ESTO PARA PISTA UNICA TAL VEZ And n <= pmTk(ntk).MaxPos Then   ' ntk por 0 22-04-2026
                         indfb = CInt(Roll.trk (n, 12 + (*po-1) * 13).dur) ' 103 --dur
                         indfa = CInt(Roll.trk (n, 12 + (*po-1) * 13).pb) ' 26-01-2022 103 pb
                    End If
                    ''    indnota =CInt(Roll.trk (n,11- semitono  + (*po -1) * 13 ).nota)
               End If
               t="": t2="":t3="":t4=""
               
               ' <====== CIFRADO ACORDE---
               
               If indfa=201 And nVerCifradoAcordes=3 Then
                    
                    cairo_set_source_rgba(c, 1, 1, 1, 1)
                    cairo_move_to(c,gap1 + (ic ) *anchofig , Penta_y)
                    
                    verticalEnOctavaVacia= 12 + (hasta-2)*13 + estoyEnOctava - desde
                    If verticalEnOctavaVacia <= NA  Then '09-03
                         notac=CInt(Roll.trk(n,verticalEnOctavaVacia ).nota) 'Rollnota
                         aconro=CInt(Roll.trk(n,verticalEnOctavaVacia ).dur) 'acordenro
                         If aconro >=1 And aconro <=43 Then  ' por ahroa tenemo 43
                              t4=RTrim(ClaseAcorde(aconro).clase)
                         End If
                         If 13 - notac >= 1 And 13 - notac <=12 Then
                              t3=RTrim(NotasEscala(13-notac)) ' C/
                              grado = BuscarGrado(t3) ' 4 en escala G
                              t3=t3+t4
                              ''   Print #1,"grado ",grado
                              If ClaseAcorde(aconro).tipo >1  Then
                                   If ClaseAcorde(aconro).tipo -1 + grado > 0 Then
                                        t3=t3+notas_esc_inicial(ClaseAcorde(aconro).tipo -1 + grado)
                                        ''     Print #1,"t3=t3+notas_esc_inicial(ClaseAcorde(aconro).tipo -1 + grado) ",t3
                                   End If
                              End If
                         End If
                         t4=""
                         indfa=0
                    End If
               Else
                    ''  t3="":t4="" ''esto borraba el final de la secuencia!
                    indfa=0
               End If
               ' =======> fin cifrado acordes----
               If t3 >"" Then
                    cairo_show_text(c, t3)
                   
                    t3=""
               End If
               
               
               If indfb = 200 And nVerEscalasAuxiliares=3 Then ' escalas auxiliares o alternativas
                    'Print #1,"ENTROA VER ESCAL AAUXILIAR"
                    cairo_set_source_rgba(c, 0, 1, 0, 1)
                    cairo_move_to(c,gap1 + (ic ) *anchofig , Penta_y)
                    cairo_line_to(c,gap1 + (ic ) *anchofig , Penta_y + 13.5 * inc_Penta )
                    notaescala=CInt( Roll.trk(n, 12  + (*po -1) * 13).vol)
                    If notaescala=0 Then
                         notaescala=1
                    End If
                    If Roll.trk(n, 12  + (*po -1) * 13).pan =3 Then
                         t2= NotasEscala(CInt( notaescala ))
                    End If
                    If  Roll.trk(n, 12  + (*po -1) * 13).pan =2 Then
                         t2= NotasEscala2(CInt( notaescala ))
                    End If
                    '      Print #1, "NOTAESCALA ",t2
                    ' 11-01-2022
                    tipoescala=CInt(Roll.trk(si, 12  + (*po -1) * 13).inst)
                    If tipoescala=0 Then
                         tipoescala=1
                    End If
                    '     Print #1," tipoescala ",tipoescala
                    armarescala cadenaes,tipoescala, notaescala, alteracion,0
                    
                    ' fin 11-01-2022
                    t2=t2+" "+ escala(tipoescala).nombre + " "+cadenaes
                    
                    cairo_move_to(c,gap1 + (ic ) *anchofig , Penta_y + 13 * inc_Penta ) '26-01
                    indfb=0
                    cairo_show_text(c, t2)
                    ''cairo_stroke(c)
               Else
                    t2=""
                    indfb=0
                    cairo_show_text(c, t2)
               End If
               
               
               ' t no puede quedar en un scope distinto se hace shared
               ' apenas usas t2 o t3 hay que borrarlas sino se pudre todo raro
               If t2 >"" Then
                    cairo_show_text(c, t2)
                   ' cairo_stroke(c)
                    t2=""
               End If
               ' NO PISAR COLOR DE OCTAVA SELECCIONADA
               If octavaEdicion<>estoyEnOctava Then ' 28-05-2025 REPOSICION COLORES DE LINEA COMPLETOS
                    cairo_set_source_rgba(c, 1, 1, 1, 1)
               End If
               ' <=========fin escalas y acordes
               
               '' ver si peudo borrar esto 10-04-2022 ÇÇÇÇ
               ' Print #1,"n semitono *po  "; n; " ";semitono; " "; *po; " ARGU: ";(11- semitono  + (*po -1) * 13)
               
               ' *po llega a 3 y cancela porque baja a 3?
               '  ESCRITURA DE NOTAS: ------->
               
               If n <=  pmTk(0).MaxPos Then
                    If Roll.trk (n,11- semitono  + (*po -1) * 13 ).nota > 0  Or Roll.trk (n,11- semitono +  (*po -1) * 13 ).dur > 0 Or Roll.trk (n,11- semitono +  (*po -1) * 13 ).onoff > 0 Then
                         ' print #1,"lugar ",11
                         '  10-04-2022 verificar si esto sigue funcionando ÇÇÇÇ colocar esapcios
                         If COMEDIT<>LECTURA Then
                              If COMEDIT=ENTRADA_NOTAS Then   ' edicion manual
                                   If espacio = (semitono +1) Then
                                        Roll.trk (n, 11-semitono + (hasta -nro) * 13 ).dur = 0
                                        Roll.trk (n, 11-semitono + (hasta -nro) * 13 ).nota = 181
                                        Roll.trk (n, 11-semitono + (hasta -nro) * 13 ).onoff = 0
                                        ''Print #1,"esta metiendo espacios?"
                                        If fijarEspacio=0 Then
                                             espacio=0
                                        End If
                                   End If
                              End If
                              ' un buen forma de borrar facil y rpido seria usando
                              ' ((n - inicioDeLectura)=curpos) y moviendoelcursor derecha izquierda
                              ' en ctrl-m borra todo de una!! implementarlo...
                              If COMEDIT=SOLO_MODIFICACION  Or COMEDIT=MODIFICACION_INSERCION Then  ' ctrl m
                                   If (espacio =semitono +1  ) And ((n - inicioDeLectura)=curpos)  Then 'semitono +1
                                        Roll.trk (n,11-semitono + (*po-1) * 13 ).dur = 0
                                        Roll.trk (n,11-semitono + (*po-1) * 13 ).nota = 181
                                        Roll.trk (n,11-semitono + (*po-1) * 13 ).onoff = 0
                                        If fijarEspacio=0 Then
                                             espacio=0
                                        End If
                                   End If
                              End If
                              
                              ' BORRADO LIBRE NO MARCA SOLO BLANCO habilita para usar nota=0  ,,,???
                              If (COMEDIT=SOLO_MODIFICACION Or COMEDIT=MODIFICACION_INSERCION)  And Borrar=1 Then
                                   If ((n - inicioDeLectura)=curpos)  Then
                                        Roll.trk (n,11-semitono + (*po) * 13 ).dur = 0
                                        Roll.trk (n,11-semitono + (*po) * 13 ).nota = 181
                                        Roll.trk (n,11- semitono + (*po) * 13 ).onoff = 0
                                        If fijarEspacio=0 Then
                                             Borrar=0
                                        End If
                                   End If
                              End If
                         End If
                         ' FIGURA ESCRITURA DE NOTAS, CAIRO SE MUEVE EN X CON ic...  anchofig*2 domingo
                         ' y solo pinta cada loop de izq a derecha partiendo siempre de 1
                         '-------------------------------------------------------------------
                         cairo_move_to(c, gap1 + ic * anchofig , Penta_y + (semitono+1 ) * inc_Penta - 4)
                         
                         '  print #1,"lugar ",12
                         indf= CInt(Roll.trk (n, 11- semitono + (*po-1) * 13).dur) 'semitono = 0 To 11
                         ' mostraremos 11- nsE + (*po-1) * 13) en parametros 2 es el y
                         '  print #1,"lugar ",13
                         If superposicion=SI And n <= pmTk(3).MaxPos Then
                              indfaux= CInt(RollAux.trk (n, 11- semitono + (*po-1) * 13).dur)
                         End If
                         
                         ''''-------------------------------------------------------------------
                         ''''-------------------------------------------------------------------
                         If (indf >= 1 And indf <= 185) Or (indf>=190 And indf <= 225) Then ' OLD REPUESTO12-03-2025 185=N roll sin duraciones
                         Else
                              indf=181
                         EndIf ' t no puede quedar en un scope dsitinto se hace shared
                         If (indfaux >= 1 And indfaux <= 185) Or (indfaux >= 190  And indfaux <= 225) Then ' OLD REPUESTO12-03-2025 185=N roll sin duraciones
                         Else
                              indfaux=181
                         EndIf ' t no puede quedar en un scope dsitinto se hace shared
                         
                         ''If Roll.trk (n, 11- semitono + (*po-1) * 13).dur=183 Then '26-feb2025
                         ' Print #1,"UN 183 DETECTADO EN CREAPENTA, n ";n
                         '''  cairo_move_to(c, gap1 + ic * anchofig , Penta_y + (semitono+1 ) * inc_Penta - 4)
                         ''EndIf
                         If indf=181 And resumen=1 Then
                              If interva > 0 Then
                                   separaenuno=separaenuno +1
                                   If separaenuno=interva Then ' ESTO ACHICA CON INTERVALO 4 O 5 YA SE APILA TODO AL PRINCIPIO
                                        separaenuno=0
                                   Else
                                        Continue For ' ESTO ACHICA
                                   End If
                              Else
                                   
                              End If
                         Else
                        cairo_set_source_rgba(c, 1, 1, 1, 1)
                              If indf = 181 Then
                                   t= "    "
                              Else
                                 
                                   t= figura(indf)
                              End If
                              If superposicion=SI And n <= pmTk(3).MaxPos Then
                                   If indfaux = 181 Then
                                        taux= "    "
                                   Else
                                        taux= figura(indfaux)
                                   End If
                              End If
                              ''cairo_show_text(c,t)
                         End If
                         
                         ' ////////dar color al font en una determinada posicion durante el play
                         If n<=jply + 6 And n<=jply - 6 And Parar_De_Dibujar=NO Then

                              cairo_set_source_rgba(c,1,0,1,1) 'me4dio violeta
                         End If
                         If indf <> 181 Then ' esto acelera un monton 181 es vacio espacio no hay nada para mostrar
                              cairo_show_text(c, t)
                         End If
                         If superposicion=SI And n <= pmTk(3).MaxPos Then
                              If indfaux <> 181 Then ' esto acelera un monton 181 es vacio espacio no hay nada para mostrar
                                   cairo_set_source_rgba(c,0,1,1,1) 'me4dio violeta
                                   cairo_show_text(c, taux)
                              End If
                              
                         End If
                         
                         ' se elimina el cursos con las notas coloreadas durante el play es suficiente
                         ' ' jmg 11-05-2021 1839 start
                         If  n<=jply + 6 And n<=jply - 6 And ( play =SI Or playb=SI Or Cplay=SI ) And Parar_De_Dibujar=NO Then ' Parar_De_Dibujar 17-06-2022
                              
                              ShowNroCol= Int(n/posishow)
                              If ShowNroCol = 0 Then
                                   curpos= n  - 1
                              Else
                                   curpos= n  - posishow ' posishow es el lugar x en el vector desde donde se leen los datos
                                   ' se supone que n esta moviendose barrieno en x
                              End If
                              
                              '''  cursor(c,n,nro,Roll)
                              cairo_set_source_rgba(c, 1, 1, 1, 1)
                         End If
                         
                         ' jmg 11-05-2021 1839 end
                         '===== LINEAS DE COMPAS  ==================================
                         If n >0 And n < MaxPos  Then
                              ' Print #1,"lugar n ",n, MaxPos
                              '  fileflush(-1)
                              ' lineas de pulso CELESTE NOVA CONFUNDE CON CTRL-N cairo_set_source_rgba(c, 0.5, 0.8, 1, 1)
                            If compas(n).nro =0  Then ' que no escriba sobre los ticks
                              If Compas(n).pulso = PPQN And Compas(n).Posi <> n Then '''negras
                                  ' cairo_set_line_width(c, 0.5)
                                   cairo_set_source_rgba(c, 0.7, 0.7, 0.7, 1)  '' GRIS ?

                                   cairo_move_to(c,gap1 + (ic ) *anchofig +anchofig , Penta_y)
                                   cairo_line_to(c,gap1 + (ic ) *anchofig +anchofig, Penta_y + 12 * inc_Penta )
                                   '    print #1, "|";
                                   cairo_move_to(c,gap2 + (ic ) *anchofig +anchofig, Penta_y + 12.5 * inc_Penta )
                                   t=Str(Compas(n).pulso)
                                   cairo_show_text(c,t)

                              EndIf
                              If anchofig > 1.3 Then 
                                If Compas(n).pulso = 48 Then ' corcheas
                                  ' cairo_set_line_width(c, 0.5)
                                   cairo_set_source_rgba(c, 0.7, 0.7, 0.7, 1)  '' GRIS ?
                                   cairo_move_to(c,gap1 + (ic ) *anchofig +anchofig , Penta_y)
                                   cairo_line_to(c,gap1 + (ic ) *anchofig +anchofig, Penta_y + 12 * inc_Penta )
                                   '    print #1, "|";
                                   cairo_move_to(c,gap2 + (ic ) *anchofig +anchofig, Penta_y + 12.5 * inc_Penta )
                                   t=Str(Compas(n).pulso)
                                   cairo_show_text(c,t)

                                EndIf
                               EndIf
                               If anchofig > 2.0 Then
                                If Compas(n).pulso = 24 Then ' semicorcheas
                                  ' cairo_set_line_width(c, 0.5)
                                   cairo_set_source_rgba(c, 0.7, 0.7, 0.7, 1)  '' GRIS ?
                                   cairo_move_to(c,gap1 + (ic ) *anchofig +anchofig , Penta_y)
                                   cairo_line_to(c,gap1 + (ic ) *anchofig +anchofig, Penta_y + 12 * inc_Penta )
                                   '    print #1, "|";
                                   cairo_move_to(c,gap2 + (ic ) *anchofig +anchofig, Penta_y + 12.5 * inc_Penta )
                                   t=Str(Compas(n).pulso)
                                   cairo_show_text(c,t)

                                EndIf
                              EndIf
                              If anchofig > 3.0 Then
                                If Compas(n).pulso = 12 Then '' fusa
                                  ' cairo_set_line_width(c, 0.5)
                                   cairo_set_source_rgba(c, 0.7, 0.7, 0.7, 1)  '' GRIS ?
                                   cairo_move_to(c,gap1 + (ic ) *anchofig +anchofig , Penta_y)
                                   cairo_line_to(c,gap1 + (ic ) *anchofig +anchofig, Penta_y + 12 * inc_Penta )
                                   '    print #1, "|";
                                   cairo_move_to(c,gap2 + (ic ) *anchofig +anchofig, Penta_y + 12.5 * inc_Penta )
                                   t=Str(Compas(n).pulso) 
                                   cairo_show_text(c,t)

                                EndIf
                              EndIf 
                            EndIf  
                              ''''If Compas(n).Posi = n Then ' cada 4 negras 384 ticks
                              if compas(n).nro > 0 Then
                    
                                   ' aca tambien tendremos las repeticiones si estan las leemos y la usamos en el play
                                   ' seri aun loop como hasta ahora pero N veces no infinitas, o sea aca solo
                                   ' grabo las N veces y comienzo de loop y en el final grabare fin loop
                                   ' print #1,"lugar ",15
                                  ' cairo_set_line_width(c, 1)

               If  OCTAVAFIJA=octavaEdicion Or OctavaEdicion=EstoyenOctava Then 'octavaEdicion=estoyEnOctava
                    If COMEDIT=ENTRADA_NOTAS Then ' edit normal ingreso nots nuevas
                         cairo_set_source_rgba(c, 0.3, 1, 0.60, 1) ' verde brillante
                    End If
                    If COMEDIT=MODIFICACION_INSERCION Then 'ctrl-m modificacion con X O MOUSE
                         cairo_set_source_rgba(c, 1, 0.8, 0.5, 1) 'rojo ?
                    End If
                    If COMEDIT=SOLO_MODIFICACION Then ' ctrl-n modificacion con nombre nota
                         cairo_set_source_rgba(c, 0.5, 0.8, 1, 1) 'celeste
                    End If
               Else
                                   cairo_set_source_rgba(c, 1, 1, 1, 1)
 
               EndIf
                                   cairo_move_to(c,gap1 + (ic ) *anchofig +anchofig , Penta_y)
                                   cairo_line_to(c,gap1 + (ic ) *anchofig +anchofig, Penta_y + 12 * inc_Penta )
                                   '    print #1, "|";
                                   cairo_move_to(c,gap2 + (ic ) *anchofig +anchofig, Penta_y + 12.5 * inc_Penta )
                                   t=Str(Compas(n).nro)
                                   cairo_show_text(c,t)

                              End If
                              '   Print #1,"lugar ",16
                              ' para trasponer por grupo on un ctrl+click en un lugar vertical no mostramos
                              If (n = pasozona1 Or n =pasoZona2 ) And SelGrupoNotaT<>2 Then '26-06-2021
                                  ' cairo_set_line_width(c, 1.5)
                                   '''cairo_set_source_rgba(c, 1, 1, 1, 1)
                                   cairo_set_source_rgba(c, 1, 1, 0.2, 1) '''amarillo ?
'--------------
                                   cairo_move_to(c,gap1 + (ic ) *anchofig +anchofig , Penta_y)
                                   cairo_line_to(c,gap1 + (ic ) *anchofig +anchofig, Penta_y + 12 * inc_Penta )
                                   '    print #1, "|";
                                   cairo_move_to(c,gap2 + (ic ) *anchofig +anchofig, Penta_y + 12.5 * inc_Penta )

'----------------
                                   cairo_move_to(c,gap3 + (ic ) *anchofig +anchofig, Penta_y + 13.5 * inc_Penta )
                                   t="("+ Str(n) + ")"
                                   cairo_show_text(c,t)
                                   
                              End If
                              ' If code > NA Then
                              ' Print #1,"mayor que NA,code ", NA,code
                              ' EndIf
                              
                              code=Roll.trk (n, repeind).nota
                              repe=Roll.trk (n, repeind).vol
                              
                              
                              If code =210 Or code=211  Then
                                   cairo_move_to(c,gap3 + (ic ) *anchofig +anchofig, Penta_y + 13.5 * inc_Penta )
                                   Select Case code
                                   Case 210
                                        t="[:"
                                        '          Print #1,"code 210, *po= ", *po, t
                                   Case 211
                                        t= Str(repe)+":]"
                                        '         Print #1,"code 211, *po= ", *po, t
                                   End Select
                                   cairo_show_text(c,t)
                              End If
                              
                         End If
                         
                        ' cairo_move_to(c, gap1 + ic * anchofig , Penta_y + (semitono +1)* inc_Penta - 6)
                         ic =ic+1 ' adelanta una posicion ???
                         
                         ''cairo_set_line_width(c, 1)
                         '''    Exit For ' sale para saltear las nota=0, dur=0 ¿?, estaba mal creo debo mostrar todo
                    Else
                         ic=ic+1
                         '------------
                         If n = MaxPos Then '18-01-2026 final de archivo MaxPos
                              cairo_move_to(c,gap1 + (ic ) *anchofig +anchofig , Penta_y)
                              cairo_line_to(c,gap1 + (ic ) *anchofig +anchofig, Penta_y + 12 * inc_Penta )
                              cairo_move_to(c,gap3 + (ic ) *anchofig +anchofig, Penta_y + 13.5 * inc_Penta )
                              t=Str(MaxPos)
                              cairo_show_text(c,t)
                         End If
                         
                         '------------
                         
                    End If
                    
               End If
               'con ic * 40 es + 32 osea ic * 40 + 32
          cairo_stroke(c)     
          Next n
          ''  Sleep 2 ' sumamos mas frenos se pone lento bajamos a 5 y da 12% max en play
          ' sin nada toma  en play 22% 10 % mas! lamitad 2.5 no sepuede valores decimales
          ' entonces 2
          'Sleep 2 ' con play 15% cpu y no pierde velocidad, f2,f3 lento
          
          
          
          
          
          
          'Else
          'print #1, " n= ";n; " posn=";posn;" MaxPos=";MaxPos;" Posishow=";Posishow
          'EndIf
          ' incremento aca ? raro lo deberia incrementar al cargar notas
          'If n  > MaxPos Then
          '  MaxPos = n
          '
          '  EndIf
          
          '--------TRAZADOI DE LINEAS VERTICALES GUIA DE COMPAS 1ERA VERSION
          
          '------------------------
          ' ENTRADAD DE NOTA NUEVA CONMOUSE: SE ELIGE LA DURACION CON LASTECLS 1 A 8
          'Y SE SELECCIONA CON EL MOUSE CLICKI ZQUIERDO,LA NOTA DESEADA.
          ' LAS OCTAVAS Y LA SNOTAS TODAS SE INVIERTE PORQUE EL VECTOR SE DIBUJA DE ARRIBA
          ' HACIA ABAJO Y COMO SE DESEA QUE LAS MAS AGUDAS ESTEN ARRIBA Y LAS MAS GRAVES ABAJO
          ' TENEMOS QUE LA OCTAVA 1 ES LA 1ERA DE ARRIBA HACIA ABAJO PERO AL INVERTIRLA
          ' ES LA OCTAVA 9 , PEOR PARA LOS CALCULOS CONTAMOS DE ARRIBA HACI AABAJO DE 1 A 9
          ' ASI LA OCATVA 3 (-1,0,1) O SEA LA 1 EN PANTALLA B1,C1 EN RELIDAD ES LA OCTAVA
          ' 7..Y B1 TIENE UN VALOR nR=(13-0-2) + (9-7)*13=37 y la PianoNota es 35
          ' restandole restar(37). Semitono va de arriba hacia abajo de 0 a 11 y
          ' nsE es la nota de carga va de 1 a 12.
          lugar=Penta_y + (semitono +1) * inc_Penta
          cairo_move_to(c, 0, lugar )
          '' TRAZADO DE LINEAS HORIZONTALES DE LA OCTAVA
          cairo_line_to(c, ANCHO - 1, lugar)
          
          
          If GrabarPenta=0 Then 'çççç NO ESTABA
               If (mousey <= lugar) And (mousey >= lugarOld ) Then
                    nsE=semitono + 1 'semitono ahora va desde 0 a 11 usado por entrada de teclado y ahroa mouse
                    nR=(11-semitono) + (*po -1 ) * 13 ''+ (desde -1)*13 ' indice de la nota en Roll , en algo será util.
                    '  If *po=1 Then
                    '   Print #8, "nR octava 1 ",nR
                    '  EndIf
                    PianoNota= nR - restar (nR)
                    ''' desèjando nsE = 11 -nR   +  (*po -1 ) * 13 + 1
               End If
               lugarOld=lugar
          Else 'çççç ELSE NO ESTABA
               nsE=semitono + 1 'semitono ahora va desde 0 a 11 usadopor entrada de tecladoy ahroa mouse
               nR=(11-semitono) + (*po -1 ) * 13 ''+ (desde -1)*13 ' indice de la nota en Roll , en algo será util.
               PianoNota= nR - restar (nR)
               
          End If
          ' ahora quiero que salga son semitono=12 asi lee las esclas y acordes
          ' o lo ponemos directamente en 12 salir del loop debe ser mas rapido?
          If semitono =11 Then ' asi no suma 1 a semitono y no pasa a ser 12
               Exit For
          End If
          
          
     Next semitono
     Sleep 1
     
     
     ' -----------------------------------------------------------
     ' PARA ENTRADA POR MOUSE SOLO DEBO DETERMINAR EL SEMITONO...
     ' y hacer nota=semiotono 1 a 11 con el mouse...el resto es automtico...
     ' nro=hasta significa que ya dibujo la octava 9, luego puede seguir dibujando
     ' hacia abajo, la ayuda
     ' screenevent keyrelease manda deltax=0
     If *po = desde Then
          If (play=SI Or playb=SI Or Cplay=SI)  Then
               cairo_set_font_size (c, font)
               t= "Si pulsar una vez ESC se detiene el play y puede dar play de nuevo ,dos veces pregunta para terminar RollMusic "
               cairo_move_to(c, 0, Penta_y + inc_Penta * 15  )
               cairo_show_text(c, t)
          End If
          If (play=NO and playb=NO and Cplay=NO)  Then
               If  menuNro=MENU_INICIAL Then
                    t = "SI CARGA UN .RTK Y LO MODIFICA PARA GRABARLO USE [ROLL=>TRACK(0)], SI CARGO UN ROLL USE [GRABAR] "
                    cairo_move_to(c, 0, Penta_y + inc_Penta * 15 )
                    cairo_show_text(c, t)
               End If
          End If
     End If
     If *po = desde And COMEDIT=LECTURA And (playb=NO AND Cplay=NO And play=NO And deltaz=0 )Then ' termino 9 octavas o la NA y ahora  + ayuda...
          cairo_set_font_size (c, font)
          'cairo_select_font_face (c, "Georgia",CAIRO_FONT_SLANT_NORMAL , CAIRO_FONT_WEIGHT_BOLD)
          t= "Flecha Abajo/Arriba o ruedita del mouse, scroll de las octavas en la ventana. F1 Ayuda Notepad "
          cairo_move_to(c, 0, Penta_y + inc_Penta * 16  )
          cairo_show_text(c, t)
          
          t = "F9/F10 achica/agranda el  font de las notas "
          cairo_move_to(c, 0, Penta_y + inc_Penta * 17 )
          cairo_show_text(c, t)
          
          t = "Entrar Notas Click en [Edicion] en , otro Click en Edit para modificar, otro Click en Edit deja de editar,ESC TERMINA LA APP"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 18 )
          cairo_show_text(c, t)
          
          t = "En modificacion o Edit: CTRL-M o CTRL-N pasa al MODO CURSOR para reemplazar insertar borrar notas, para volver a Edit Ctrl-P"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 19 )
          cairo_show_text(c, t)
          
          t = "-/+ achica/agranda el area y altura de las octavas dentro de la ventana "
          cairo_move_to(c, 0, Penta_y + inc_Penta * 20 )
          cairo_show_text(c, t)
          
          t = "AvPag/RePag scroll de las octavas mas rapido "
          cairo_move_to(c, 0, Penta_y + inc_Penta * 21 )
          cairo_show_text(c, t)
          
          t = "Ctrl-Click en [Reproducir] Play con scroll e iluminacion de notas, o barra espaciadora"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 22 )
          cairo_show_text(c, t)
          
          t = "Configuracion, Tempo. Port Salida MIDI-OUT,Canales"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 23 )
          cairo_show_text(c, t)
          
          t = "Pulsar F1 Para Un Notepad Con Ayuda Preliminar mas detallada, puede estar incompleta y no ser lo ultimo"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 24 )
          cairo_show_text(c, t)
          
          t = "En el  algunos funcionan con Ctrl-clik otros con click solamente o ALT"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 25 )
          cairo_show_text(c, t)
          
          t = "En modificacion o Edit, se pasa de una octava a otra para editarla, deslizando el mouse hasta el extremo derecho de la octava deseada, eso iluminara las lines de verde"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 26 )
          cairo_show_text(c, t)
          
          t = "la octava en edicion. (No hay vocales acentuadas, Cairo, la libreria grafica usada, no las maneja con font simples)"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 27 )
          cairo_show_text(c, t)
          
          t = "F2/F3 comprime - expande horizontalmente la secuencia proporcionalmente, se puede editar tambien"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 28 )
          cairo_show_text(c, t)
          
          t = "En Edit entrar notas: 1) duracion 1 a 9, luego el nombre CDEFGAB o Ctrl+ nombre para sostenidos "
          cairo_move_to(c, 0, Penta_y + inc_Penta * 29 )
          cairo_show_text(c, t)
          
          t = "En Lectura navegar a derecha o izquierda con Flecha horizontales O CTRL IZQ,O CTRL DER MAS RAPIDO, arriba abajo con Flechas Verticales O RePAg AvPAg"
          cairo_move_to(c, 0, Penta_y + inc_Penta * 30 )
          cairo_show_text(c, t)
          
          t = "En Lectura seleccionar zona entre 2 posiciones,con Ctrl+Click en cualquier parte de la posicion deseada de la octava deseada, repetir hacia derecha para la 2da posicion "
          cairo_move_to(c, 0, Penta_y + inc_Penta * 31 )
          cairo_show_text(c, t)
          
          t = "Para ver el Final de la pista pulsar Tecla FIN, principio INICIO,  "
          cairo_move_to(c, 0, Penta_y + inc_Penta * 32 )
          cairo_show_text(c, t)
     End If
     '/
     
     ' si estoy en esta octava ...edicion solo para esa octava segun posicion
     ' del mouse automaticamete iluminar
     If GrabarPenta =0 Then
          If ( Penta_y <= mousey) And ((Penta_y + 12 * inc_Penta) >= mousey)  Then
               ' estoy en una octava
               ''  If MouseButtons And 1 Or MouseButtons And 2 Then
               ' If  MouseButtons And 2 Then
               If mousex > ANCHO3div4 Then
                    estoyEnOctava = *po  '<========== DETERMINACION DE OCTAVA DE TRABAJO
               EndIf '' KIKIKI
               
               EnOctava=1
               ' CURSOR
               If COMEDIT=SOLO_MODIFICACION or COMEDIT=MODIFICACION_INSERCION  Or play=SI Or playb=SI   Then ' ctrl-m y ctrl-n ch
                     cursor(c,posishow,nro,Roll) ' posicion por n 26-10-2021 se arreglo curpos
               End If
               
               
               
               'PERO PIERDO EL COLOR MARILLO DEL CURSOR
               
               cairo_set_source_rgba c, 0, 0, 0, 1
               
               
          End If
          
     Else
          
          If COMEDIT=SOLO_MODIFICACION   Or play=SI Or playb=SI  Then ' solo ctrl-m ?
               cursor(c,posishow,nro,Roll) ' posicion por n 26-10-2021 se arreglo curpos
               '' YA PROBADO
               '''cursor(c,posicion,nro,Roll) ' posicion por n 26-10-2021 se arreglo curpos
          End If
          
          cairo_set_source_rgba c, 0, 0, 0, 1 ''' NEGRO POR ACA VER SI AFECTA AL MENU
          
     End If
     
     
     '---------
     If GrabarPenta=0 Then
          If ((Penta_y + 12 * inc_Penta) <= mousey) And ((Penta_y + 14 * inc_Penta) >= mousey)  Then
               EnOctava = 0  ' n oestoy en ningun octava es el intervalo entre octavas
               estoyEnOctava=90 ' esto dio error corregido, todas las funciones no deben usar este valor
          End If
     End If
     
     *po = *po -1 ' 4 -1 = 3
     If *po = desde -1 Then  ' 22-09-2021 < estaba mal es = ej 4 a 8 -> 4-1=3 ya ejecuto la 3 me voy
          *po = 99
          Exit Sub
     End If
     '           ================  MENUES CONTEXTUALES GRAFICOS PARA MOUSE ==================
     If  COMEDIT<>LECTURA Then
          If ArmarMenuModif=TRUE   Then
               If  COMEDIT=MODIFICACION_INSERCION  Then 'solo ctrl-m
                    'print #1,".............SUBRUTINA........................................."
                    'print #1,"(9) ESTADO MUESTRA  COMANDOS"
                    'print #1,"ArmarMenuModif=TRUE  And COMEDIT=TRUE And (cursorVert = 1 or  cursorHori = 1 )"
                    'print #1,"posicion curpos MaxPos,posn ", posicion, curpos, MaxPos,posn
                    If savemousex > 0 Or savemousey > 0 Then
                         usamousex=savemousex
                         usamousey=savemousey
                    Else
                         usamousex=mousex
                         usamousey=mousey
                    End If
                    
                    Var  cface => cairo_ft_font_face_create_for_ft_face( ftface, 0 )
                    
                    Dim As String  text0 => "BLANQUEAR"
                    Dim As String  text1 => "INSERTAR"
                    Dim As String  text2 => "FIN INSERTAR"
                    Dim As String  text3 => "MODIFICAR"
                    Dim As cairo_text_extents_t extents
                    
                    
                    If mousey > 50 Then
                         cairo_set_font_face( c, cface )
                         cairo_set_font_size( c, 30 )
                         cairo_set_source_rgba( c, 1, 1, 1, 1 )
                         
                         
                         If menuMouse = 0 Then
                              cairo_move_to( c, usamousex, usamousey -110 )
                              cairo_text_extents( c, text0, @extents )
                              cairo_show_text( c, text0 )
                              menuMouse = 1
                              '  print #1,"BLANQUEAR BORRAR SIN ELIMINAR"
                              Exit Sub
                         End If
                         
                         If menuMouse = 1 Then
                              cairo_move_to( c, usamousex, usamousey -80 )
                              cairo_text_extents( c, text1, @extents )
                              cairo_show_text( c, text1 )
                              menuMouse = 2
                              '   print #1,"INSERTAR"
                              Exit Sub
                         End If
                         If menuMouse = 2 Then
                              cairo_move_to( c, usamousex, usamousey -50 )
                              cairo_text_extents( c, text2, @extents )
                              cairo_show_text( c, text2 )
                              menuMouse = 3
                              '  print #1,"FIN INSERTAR"
                         End If
                         If menuMouse = 3 Then
                              cairo_move_to( c, usamousex, usamousey -20 )
                              cairo_text_extents( c, text3, @extents )
                              cairo_show_text( c, text3 )
                              menuMouse = 0
                              '  print #1,"MODIFICAR"
                         End If
                         
                    End If
                    If savemousex=0 Or savemousey=0 Then
                         savemousex=mousex
                         savemousey=mousey
                    End If
                    
               End If
          End If
          If SeleccionarNuevaNota=TRUE   And VolverEntradaDatos=FALSE Then
               ' SI SE SELECCIONA INSERTAR O MODIFICAR Y DUR=0 THEN IMPRIMIR
               ' "ELIJA ANTES UNA DURACION"
               'print #1,".............SUBRUTINA........................................."
               'print #1,"(10) ESTADO SELECCIONAR DURACION O CTRL-P/cTRL-p"
               'print #1,"posicion curpos MaxPos,posn ", posicion, curpos, MaxPos,posn
               
               If savemousex > 0 Or savemousey > 0 Then
                    usamousex=savemousex
                    usamousey=savemousey
               Else
                    usamousex=mousex
                    usamousey=mousey
               End If
               
               Var  cface => cairo_ft_font_face_create_for_ft_face( ftface, 0 )
               Dim As String text(1 To 10) =>{"O","P","I","L","F","E","X","H", _
               "CURSOR (ctrl-m)", "VOLVER (ctrl-p)"}
               
               Dim As cairo_text_extents_t extents
               
               
               If mousey > 50 Then
                    cairo_set_font_face( c, cface )
                    cairo_set_font_size( c, 30 )
                    cairo_set_source_rgba( c, 1, 1, 1, 1 )
                    Dim i As UByte
                    
                    For i= 1 To 8
                         cairo_move_to( c, usamousex -90 + (i-1)*30, usamousey +10 )
                         cairo_text_extents( c, text(i), @extents )
                         cairo_show_text( c, text(i) )
                    Next i
                    
                    ' <= control-m O P
                    If COMEDIT=ENTRADA_NOTAS Then
                         cairo_move_to( c, usamousex -60 , usamousey +50 )
                         cairo_text_extents( c, text(9), @extents )
                         cairo_show_text( c, text(9) )
                    End If
                    If COMEDIT=MODIFICACION_INSERCION  Then
                         cairo_move_to( c, usamousex -60 , usamousey -40 )
                         cairo_text_extents( c, text(10), @extents )
                         cairo_show_text( c, text(10) )
                    End If
                    
                    '     menumouse = 0
                    '  EndIf
                    
               End If
               If savemousex=0 Or savemousey=0 Then
                    savemousex=mousex
                    savemousey=mousey
               End If
          End If
     End If
     Exit Sub
     
     fail:
     Dim errmsg As String
     If  Err > 0 Then
          errmsg = "FAIL Error " & Err & _
          " in function " & *Erfn & _
          " on line " & Erl & " " & ProgError(Err)
          Print #1, errmsg
          Print #1,"repeind ",repeind
          Print #1,"hasta ",hasta
          Print #1,"12+(hasta-2)*13+hasta ",12+(hasta-2)*13+hasta
          Print #1,"Roll.trk (n,11- semitono  + (*po -1) * 13 ).nota > 0 Or       Roll.trk (n,11- semitono +  (*po -1) * 13 ).dur > 0 Then"
          Print #1, "n ,semitono, *po ",n, semitono, *po
          Print #1, "11- semitono ", 11-semitono
          Print #1," (*po -1) * 13 "; (*po -1) * 13
          Print #1, "11- semitono  + (*po -1) * 13 "; 11- semitono  + (*po -1) * 13
Print #1,"maxpos ";pmTk(0).MaxPos; " n "; n  
Print #1, "NB NA "; NB, NA
fileflush(-1)
          
          
     End If
     
     
End Sub

Sub barrePenta (c As cairo_t Ptr, Roll as inst  )
     '------------------
     '''NroCol=(ANCHO / anchofig ) - 4 07-03 lo puse pero no se si ahce cancelar
     '' no no es esto...lo que hace cancelar...
     Dim i As Integer
     
     For i = desde To hasta ' 3 a 8 por omision
          nro = i
''    Dim t1 As Double
''    t1 = Timer
         threadcreaPenta = ThreadCall   creaPenta (c, Roll )
         ''SetThreadPriority(threadcreaPenta , THREAD_PRIORITY_HIGHEST) ''20 ) ' SI NO LO ACELERO PARPADEA NODIBUJA TODO PORQUE QUEDA LENTO
         ThreadWait threadcreaPenta

''     Print #1,  "Trabajo real: "; (Timer - t1) * 1000; " ms" '''25 MSEG
''' SIN THREAD NI PRIORIDAD TARDA 40 MSEG * 8 PCTAVAS = 320 MSEG
''' 25 mseg * 8 = 200 mseg ganamos 120 mseg!! con 4 nucleos
''' lo maximo que seaceleraria es con 8 nucleos si barra 8 octavas
''' por 0mision barro desde 4 a 8 4 octavas  25 * 4 = 100 mseg            
             'endif

          If *po = 99 then ''''saco esto no se porque 03-11-2025 Or *po=3 Then
               *po = hasta -1 ' 8 por ejemplo => *po=7
               Exit For

          End If
        ' Sleep 3 
     Next i
     '''Sleep 15
     
End Sub

'Roll Main Loop ACA NO APARECE EL VECTOR DE ROLL


sub  RollLoop (ByRef param As pasa) ' (c As cairo_t Ptr, Roll As inst)
'' LO QUE GUARDAMOS EN TRACK nota es PianoNota directo para tocar 
'' en ROLL se carga el semitono de 1 a 12 en ).nota 
'' en Roll grafico calculamos la pianonota en funcion del nR el indice del vector
'' y esa pianonota se usa para tocar pero el valor de nota de Roll no
'' sirve para tocar directamente se deduce.. en Track si es directo no se deduce
'' no se gurda lso semitonos 
''PianoNota=nR -restar(nR)  nR el indice del vector

     On Local Error Goto fail
     ' 15-02-2026           
     MenuNew=MENU_INICIAL
     FILEFLUSH(-1)
     CerrarGraficodesdeCtrl =0
     Dim As Integer ubiroll,ubirtk,encancion
     ' PORACA CANCELA '''' JMGDEBUG
     abrirRollCargaMidi=2 ' no permite cargar Roll ya esta cargado
     ' si  levantamos un plano de midi despues de cargar roll
     Dim midionof As Integer
     'NO BORRAR VECTOR ROLL SI TIENE DATOS:
     If MaxPos <=6 Then ' no borra Roll cuando cierro y abro el grafico pero tengo datos
          c=param.c
          Roll=param.Roll
          ubiroll=param.ubiroll
          ubirtk=param.ubirtk
          encancion=param.encancion
          Print #1,"TEST ROLLLOOP param.ubiroll ",.param.ubiroll
          Print #1,"titulosTk(0) ", titulosTk(0)
     End If
     
     If NombreCancion > "" Then
          abrirRoll=REABRIR_ROLL_CON_DATOS_CARGADOS
     End If
     ALTO=param.alto
     ANCHO=param.ancho
     ANCHO3div4 = ANCHO *3 / 4
     midionof=param.midionof
     
     Print #1,"//////////////midionof ";midionof
     If midionof = 4 Then  ' volcado de midi
          MIDIFILEONOFF=HABILITAR
     End If
     
     '  print #1,"rollLoop ubirtk ",ubirtk
     '  print #1,"rollLoop ubiroll ",ubiroll
     
     ' print #1,"param.ancho ",param.ancho;" param.alto ";param.alto
     ' print #1,"posicion ", posicion
     ' Print #1,"ancho, alto", ANCHO, ALTO
     ' Print #1, "EN ROLLLOOP cargaCancion DEBE SER 1 EN INICIO ",cargaCancion
     '    If hwnd =0 Then   ,GFX_WINDOWED
     ' 07-02-2025 CAMBIAMOS DE 32 BITS A 24 PARECE ANDA ALGO MAS RAPIDO¿?
     ' anda con los 3 drivers OpenGL DirectX y GDI ....
     Dim resultado As Long
     ScreenControl  SET_DRIVER_NAME, "GDI" '''"Direct2D" '''
     ' LOS PIXELS ESTABAN EN 24 LO LLEVE A 16 VEMOS SI ANDA MAS RAPDIO Y CONSERVA TODO
     ' SAQUE 2 PAGINAS A 1 NO USO MAS QUE UNA PAGINA PARA DIBUJAR
     'si usara dos paginas podria ser mas rapido?
     If usarmarco= 3 then
          resultado = ScreenRes ( ANCHO, ALTO ,24 ,1 , GFX_HIGH_PRIORITY)
     Else
          resultado = ScreenRes (ANCHO, ALTO, 24 ,1, GFX_NO_FRAME Or GFX_HIGH_PRIORITY)
     End If
     
     
     '    print #1,"param.titulo ",param.titulo
     WindowTitle param.titulo
     ScreenControl GET_WINDOW_POS, x0, y0
     ScreenControl(fb.GET_WINDOW_HANDLE,IhWnd)
     hwnd = Cast(hwnd,IhWnd)
     
     ' datos recibidos
     '  print #1,"datos recibidos en rooloop nombre ", nombre
     '  print #1,"datos recibidos en rooloop desde,hasta ", desde, hasta
     '  print #1,"datos recibidos en rooloop *po ", *po
     '  print #1, "ubound roll.trk 2 ",ubound(roll.trk,2)
     '  End If
     'Dim Roll As inst
     ' @Roll(1) = *pRoll
     'Dim As Integer pid = GetCurrentProcessId()' , pid_parent = 0
     abrirSecuencia(20)
     ' print #1 ,"pid", pid
     ' EXISTE CAIRO_FORMAT_RGB24 TAMBIEN PARA ELLOS DEBO CREAR SCREENRES CON 24, NO SE CONQUE ANDA MEJOR
     ' 24 USA MENSO RECURSOS??? ES MAS RAPISO NO SE , ES MAS RAPIDO OPENGL O GDI? DEJE DE USAR GDI VEREMOS
     Var surface = cairo_image_surface_create_for_data(ScreenPtr(), CAIRO_FORMAT_ARGB32, ANCHO, ALTO, stride)
     c = cairo_create(surface)
     Var surf2 = cairo_image_surface_create_for_data(ScreenPtr(), CAIRO_FORMAT_ARGB32, ANCHO, 50, stride)
     cm = cairo_create(surf2)
     
     /' AL CARGAR OCTAVAS MENOS QUE 1 9 SEGUIMOS EL DESDE E INCREMENTAMOS O DECEMENTAMON INC_pENTA
     1 A 2  64 UP
     2 A 3 54 UP
     3 A 4 44 UP
     4 A 5 30 UP
     5 A 6 15 UP
     6 A 7  0 UP
     7 A 8  6  DOWN
     8 A 9  9 DOWN
     '/
     
     inc_Penta = Int((ALTO -1) /40) - deltaip
     
     'llena la surface con nro_penta
     'nro_penta = ((ALTO - 1)- BordeSupRoll)/(inc_Penta * 4)
     
     ' Print nro_penta
     
     BordeSupRoll = Int((ALTO ) /18)
     inc_Penta = Int((ALTO - BordeSupRoll) /(40))
     BordeSupRoll = BordeSupRoll -  66* inc_Penta ' de inicio muestro octava 4 la central C3
     
     Select Case desde
     Case 1
          BordeSupRoll = BordeSupRoll + 64 * inc_Penta
     Case 2
          BordeSupRoll = BordeSupRoll + 54 * inc_Penta
     Case 3
          BordeSupRoll = BordeSupRoll + 44 * inc_Penta
     Case 4
          BordeSupRoll = BordeSupRoll + 30 * inc_Penta
     Case 5
          BordeSupRoll = BordeSupRoll + 15 * inc_Penta
     Case 6
     Case 7
          BordeSupRoll = BordeSupRoll - 15 * inc_Penta
     Case 8
          BordeSupRoll = BordeSupRoll - 30 * inc_Penta
     Case 9
          BordeSupRoll = BordeSupRoll - 44 * inc_Penta ' 16-09-2021
          
     End Select
     
     ' print #1,"BordeSupRoll ",BordeSupRoll
     'no se usa en ningun lado nro_penta = ((ALTO - 1)- BordeSupRoll)/(inc_Penta * 4)
     ' print #1,"INSTANCIA ", instancia
     
     ' Print #1,"call roolloop, tipoescala",tipoescala_inicial
     ' Print #1,"call roolloop, notaescala",notaescala_inicial
     'If cargacancion=CARGAR_NO_PUEDE_DIBUJAR Then SOLO PARA DREBUG
     
     ' Print #1,"4 ROLLLOOP ENTRA A CARGAR PISTAS 1ERA VEZ cargaCancion ES 1 SI O SI ",cargaCancion
     'EndIf
     
     If ubiroll > 0 Then  ' CARGA DE ARCHIVOS POR LINEA DE COMANDO DE ROLLMUSIC
          ' le podemos dar play automaticamente,,,
          '  Print #1,"cargo archivo desde rollLoop"
          nombre = titulosTk(0)
          '   Print #1,"nombre",nombre
          '   Print #1,"tituloTk(0) ",titulosTk(0)
          CargaArchivo (Roll,ubiroll) ' aca ajusta ubiroll a 2
          s5=2
          ROLLCARGADO=TRUE
          NADACARGADO=FALSE
          MenuNew=MENU_INICIAL
          cierroedit= 0
          param.ubiroll=ubiroll ' vale 2
          portout=CInt(pmTk(0).portout)
          thread2 = ThreadCall  playAll(Roll)
          Playb=SI
          
          ' abrir ports si no estan abiertos
          GrabarPenta=0 ' para que en PlayAll abra los ports
          
     End If
     
     If ubirtk > 0 Then ' ya tengo el nommbre en linea de comando
          '  print #1,"carga track desde linea de comando,  nombre antes   ",titulosTk(0)
          nombre = titulosTk(0)
          
          CargarTrack (Track() , 0, ubirtk ) ' ntk=0
          If nombre > ""  Then '16-01-2022 crach si se cancela la carga
               '    print #1,"carga track veo nombre despues ", titulosTk(0)
               TrackaRoll (Track(),0,Roll,"ubirtk>0") ' ntk=0
               'Print #1," desde 892 ";desde
               '    print #1,"TrackaRollcarga rtk veo nombre ", titulosTk(0)
               RecalCompas (ritmo)
               TRACKCARGADO=TRUE
               NADACARGADO=FALSE
               ubirtk=2
          Else
               TRACKCARGADO=FALSE
          End If
          
          '  print #1,"despues RecalCompas veo nombre ", titulosTk(0)
          MenuNew=MENU_INICIAL
          cierroedit= 0
          ubirtk=0
          param.ubirtk=0
          ' abrir ports si no estan abiertos
          GrabarPenta=0 ' para que en PlayAll abra los ports
          portout=CInt(pmTk(0).portout)
          thread2 = ThreadCall  playAll(Roll)
          Playb=SI
          
     End If
     
     
     If instancia = ARG7_NOMBRECANCION  Then ' 04-03-2024 LOGRE LEVANTAR CANCION EN UN ROLL EXTERNO
          ' CANCELA LA REPRODUCCION DEBERIA HABILITARLA VEREMOS
          If NombreCancion > ""  Then
               '  Print #1, "rollloop instancia ", instancia
               '  Print #1, "rollloop NombreCancion ", NombreCancion
               
               '' carga de cancion porlinea de comandos
               cargacancion=CARGAR_NO_PUEDE_DIBUJAR
               CargarPistasEnCancion ()
               cargariniciotxt(NombreCancion, CANCION)
               instancia=ARG107_FICTICIO  ' ficticio para que entre al if de TAB pero  que no entre en el resto ni aca
               param.encancion=CON_CANCION
               RecalCompas(ritmo)
               clickpista=SI 'abre tab una sola vez seposiciona en psita 1
          End If
     End If
     
     
     Dim  As UByte   huboerror
     Dim  As integer contid=0 ' 1 to 24 maximo son 12 on y 12 off en acorde
     Dim  As Integer nroPartesNota'',nnn=0
     ' -----------------
     
     edity1 = 1 ' botton Edit bordeSup
     edity2 = 50 ' botton Edit bordeInf
   '''   MutexLock MutexSincro
     ''''stride = cairo_format_stride_for_width(CAIRO_FORMAT_ARGB32, ANCHO)
     Do ' nro 1 1182 TERMINA EN 7538 O FINMAIN1 
          ''arranquedo1=Timer
          '' Create a cairo drawing context, using the FB screen as surface.
          '' l originalestba mal sizeof(integer ) es mu chico debe ser 4
          '' esto solo ejecutar si hay cambio de tamaño!!
          
          stride = cairo_format_stride_for_width(CAIRO_FORMAT_ARGB32, ANCHO)
          
          ' ------para reducir el consumo de recursos por ahora al tocarpistas MIDI
          ' o grabar pistas midi con una cancion o track o roll cargado no escribimos nada en pantalla grafica
          ' queda congelado en los 1eros compasaes mostrados al terminar esos procesos mencionados
          ' se se libera la escrituta al grafico...vermeos si sirve para seguirgrabando pistas y reproduciendo
          ' en mejores condiciones,,,
          If  cargaCancion=CARGAR_NO_PUEDE_DIBUJAR  Or Parar_De_Dibujar=SI Or  GrabarEjec=GrabarPistaEjecucion Then
               ' esta cargando cancion
               'Locate 5,10
               'Print "CARGANDO ...PISTA Nro ", ntk
               'Sleep 100
               s5=2 ' el loop principal necesita menos cpu
          Else
               
               '--------------
               '''' If  terminar=0 And GrabarEjec=0 Then  '16-06-2022
               If terminar=NO_TERMINAR_BARRE_PANTALLA Or Parar_De_Dibujar=NO Then
                    ScreenLock()
               Else
                    ScreenUnLock()
                    
               End If
               cairo_set_source_rgba c, 0, 0, 0, 1
               cairo_paint(c)
               cairo_set_line_width(c, 1)
               If s1 = 1 Then   s1=0 EndIf
               If s2 = 1 Then   s2=0 EndIf
               If s6 = 1 Then   s6=0 EndIf
               If s7 = 1 Then   s7=0 EndIf
               If s8 = 1 Then   s8=0 EndIf
               If s9 = 1 Then   s9=0 EndIf
               If s10 = 1 Then   s10=0 EndIf
               If s11 = 1 Then  Sleep 500:s11=0 EndIf
               If s12 = 1 Then  s12=0 EndIf
               If s13 = 1 Then  s13=0 EndIf
               If s14 = 1 Then  s14=0 EndIf
               ''''If s15 = 1 Then  Sleep 500:s15=0 EndIf
               If suenaunavez=1 Then Sleep 400:suenaunavez=0 EndIf
               If canRecal=1 Then Sleep 400:canRecal=0 EndIf
               inc_Penta = Int((ALTO -1) /40) - deltaip
               ' ----------------------------------------------------------------------------
               '''    cairo_set_antialias (c, CAIRO_ANTIALIAS_DEFAULT) 'hace mas lental cosa pero nomeafecta
               '---------------------------------------------------------------
               '---------<======= ESCALAS AUXILIARES INSERCION ================>
               ' --------------------------------------------------------------
               
               If cambioescala=1 And pasoZona1 > 0 Then ' creamos una posicion con cambio de escala en pasoZona1
                    tipoescala=tipoescala_num
                    notaescala=notaescala_num
                    
                    Dim As Integer k,vacio
                    For K=desde To hasta -1 ' queda entre 2 octavas ,corregido  26-01-2022
                         ' Print #1,"CARGO FOR !!! NOTA 30 DUR 200, k, pasozona1, NA ", "K=";K, pasoZona1,NA
                         vacio= 12 +(k -1) * 13 'K=4 -> 51
                         '   Print #1,"vacio,tipoescala ",vacio, tipoescala
                         '   Print #1,"vacio,notaescala ",vacio, notaescala
                         Roll.trk(pasozona1, vacio).inst=CUByte(tipoescala)
                         Roll.trk(pasozona1, vacio).vol= CUByte(notaescala)
                         
                         Roll.trk(pasozona1,vacio ).nota = 30  ' 30 INDICA CAMBIO ESCALA AUXILIAR
                         Roll.trk(pasozona1,vacio ).dur  = 200
                         '     Print #1,"Roll.trk(pasozona1,k ).nota ",Roll.trk(pasozona1,k ).nota, k
                         '     Print #1,"Roll.trk(pasozona1,k ).dur ",Roll.trk(pasozona1,k ).dur,k
                         If  alteracion="sos" Then
                              Roll.trk(pasozona1, vacio).pan = 3
                         End If
                         If   alteracion="bem" Then
                              Roll.trk(pasozona1, vacio).pan = 2
                         End If
                    Next K
                    
                    ' nota=30 , dur=200 indicara cambio de escala
                    guiaEscala(indEscala).posicion=posicion
                    cambioescala=0
                    pasoZona1=0
                    
                    '            sigue en crea_penta donde al barer el roll va leyendo las escalas auxiliares
               End If
               '05-02-2022 usamos threarPenta ya definida global
               ' se supone que la direccion es unica y se reusa no se la crea muchas veces
               ' es mejor no ¿? zas je
               ' cairo_text en creaPenta hace cancelar la salida desde Ventana Ctrl
               ' evitamos escribir a grafico si ya estamso saliendo ,,,
               
               
          End If

''VAMOA A LLAMAR ESTA RUTINA CADA TANTOS MILISEGUNDOS
'' CADA 10 MSEG VEREMOS

 
           If (terminar=NO_TERMINAR_BARRE_PANTALLA Or Parar_De_Dibujar=NO)  Then
                 
               '''''       Print #1,"DESDE HASTA ", desde , hasta
                  ''    MutexLock MutexSincro
                Dim i As Integer
          '      If i=0 Then   
          '         i = desde
          '      Else 
          '         i = i +1
          '      EndIf
          '      nro = i    
          '      If i= hasta +1 Then  ' 3 a 8 por omision
          '         i=desde
          '      EndIf  
          '     For i= desde To hasta
          '       nro = i
                 threadPenta = ThreadCall barrePenta (c, Roll )
                 ThreadWait threadPenta
     
          ''       SetThreadPriority(threadPenta,THREAD_PRIORITY_HIGHEST)
          '       If *po = 99 then ''''saco esto no se porque 03-11-2025 Or *po=3 Then
          '          *po = hasta -1 ' 8 por ejemplo => *po=7
               ''Sleep 5 '16-05-2026
               'Call Sleep with 25ms or less to release time-slice when waiting for user input
               ' or looping inside a thread. This will prevent the program from
               ''unnecessarily hogging the CPU.

          '          Exit for
          '       End If
                  
          '    Next i 
                 pubi=0
                 If VerMenu=1 Then
                    GetMouse mouseX, mouseY, , MouseButtons
                         menu(c,cm, posicion,menuNro, Roll,ubiroll,ubirtk)
                    cairo_stroke(c)
                    botones(hWnd, cm, ANCHO,ALTO) ' este despues sinocrash
                    cairo_stroke(cm) ' cm despues de c sino crash
                End If
                '''MutexUnLock MutexSincro
                If   INICIO_BARRIDO >=1 Then
                     detenerpantalla()
                     INICIO_BARRIDO =0
                Else
                     INICIO_BARRIDO=INICIO_BARRIDO+1    
                EndIf
           Else
              INICIO_BARRIDO=INICIO_BARRIDO+1
                If   INICIO_BARRIDO >=SALTOS_BARRIDO Then ''02-12-2026 70 veces menos de escritura a pantalla
                     arrancarpantalla()
                     INICIO_BARRIDO =0
                EndIf
  
           EndIf
                 
          ScreenUnLock()

            ''' Sleep 41   ''' a 48 FPS ,,,,41ms -> 24 FPS, 16ms -> 60 FPS , 21ms-> 48 FPS  22-07-2026
          
          
          
          
          '' ---------------  LOOP 2 -----ESTE LOOP SE EJECUTA UNA SOLA VEZ PERO SI LO SACO NO ANDA JAJAJAJA
          Do  ' do nro 2 O FIN LOOP2
               'Print #1,"1051 do 2, ROOLLOOP DESDE "; desde
               
               '---------
               'simulamos TAB para cargaCancion=CARGAR_NO_PUEDE_DIBUJAR cuando recien se carga la cancion
               ' no permitimos cambio de track durante el play aveces trae problemas
               ' por la apertura de ports hay que analizar, no deberia el play de cancion
               ' solo usar los tracks y lo visual es solo Roll
               ' lo habilitamos de nuevo para observar si ocurren erroes de nuevo
               ' 23-02-2022, lo q debo hacer es no permitir entrar si se esta usando
               '  playAll  play=0 y lo mismo en PlayAll no usar PlayCancion si esta
               ' ejecutando PlayAll de unsa sola pista...
               'Print #1,"1062  DO2 ROOLLOOP DESDE GrabarPenta "; desde,GrabarPenta
               '' esta table es distinta a la otra cual vale??
               ''#define THREAD_PRIORITY_LOWEST         // -2
               ''#define THREAD_PRIORITY_BELOW_NORMAL   // -1
               ''#define THREAD_PRIORITY_NORMAL         // 0
               ''#define THREAD_PRIORITY_HIGHEST        // + 2
               ''#define THREAD_PRIORITY_ABOVE_NORMAL   // + 1 30
               ''#define THREAD_PRIORITY_TIME_CRITICAL  // 15 or 31
               ''#define THREAD_PRIORITY_IDLE           // 1 or 16
               
               ''''If MultiKey(SC_TAB) And (instancia=ARG0_EN_LINEA Or instancia= ARG107_FICTICIO) And CANCIONCARGADA   Or clickpista=1   Then 'And playb=NO
               If (pulsotab=1 Or pulsotab =-1) And (instancia=ARG0_EN_LINEA Or instancia= ARG107_FICTICIO) And CANCIONCARGADA   Or clickpista=1   Then
                    thread3= threadcall TABTAB() '''GetCurrentThread()
                    Print #1,"PULSOTAB ES 1 LLAMA A TABTAB"
                    ' - 1: lowest
                    '  - between 2 and 15: below normal
                    '  - 16:  normal
                    '  - between 17 and 30: above normal
                    '  - 31: highest
                    '  - 32: time critical
                    clickpista=0
                    SetThreadPriority(thread3 , 20 ) 'decia 1 'THREAD_PRIORITY_HIGHEST ) decia 32 critical
                    ThreadWait thread3
                    pulsotab=0
                    Exit Do
               End If
               
               If MultiKey(SC_CONTROL) And MultiKey(SC_M)  Then ' modificar con X o insertar con Insert y I
                    If COMEDIT<>LECTURA Then
                         modifmouse=3
                         COMEDIT=MODIFICACION_INSERCION
                    End If
                    
                    
                    agregarNota=AGREGAR
                    menuMouse = 0 ' INICIA EL MENU CONTEXTUAL PARA IMPRIMIR LOS LABELS DEL MENU
                    nota=0
                    DUR=181
                    trasponer=0
                    curpos= Int((mousex - gap1)/anchofig)
                    notacur=nsE
                    parametros=0
                    lockip=1
               End If
               
               'If MultiKey(SC_CONTROL) And MouseButtons And 1  Then ' modificar con X o insertar con Insert y I
               ' If COMEDIT<>LECTURA Then
               '    COMEDIT=MODIFICACION_INSERCION
               ' EndIf
               
               
               ' agregarNota=0
               ' menuMouse = 0 ' INICIA EL MENU CONTEXTUAL PARA IMPRIMIR LOS LABELS DEL MENU
               ' nota=0
               ' DUR=0
               ' trasponer=0
               ' curpos= Int((mousex - gap1)/anchofig)
               ' notacur=nsE
               ' parametros=0
               ' lockip=1
               'EndIf
               
               
               If MultiKey(SC_M) And MultiKey(SC_ALT) Then ' menu Roll inicial
                    menunew=MENU_INICIAL
                    COMEDIT=LECTURA
                    agregarNota=AGREGAR
                    menuMouse = 0
                    nota=0
                    DUR=0
                    trasponer=0
                    VerMenu=SI
                    parametros=0
                    cierroedit= 0
               End If
               
               If MultiKey(SC_LSHIFT) And MultiKey(SC_M)  Then ' ver  menu durante play por eje para cambiar patch
                    If s9=0 Then
                         s9=1
                         If VerMenu=SI Then
                              VerMenu=NO
                         Else
                              VerMenu=SI
                         End If
                         Sleep 100
                    End If
               End If
               
               If MultiKey(SC_ALT) And MultiKey(SC_E) Then ' edicion Roll
                    menunew=EDIT_POR_TECLADO '''12
                    trasponer=0
                    If COMEDIT<>LECTURA Then
                         COMEDIT=ENTRADA_NOTAS
                         'If CANCIONCARGADA=TRUE Then ''13-05-2026 tratamos de remedar una edicion aislada sin cancion
                         '   MaxPos=pmTk(ntk).MaxPos ''13-05-2026
                         '   posn=MaxPos-6  ''13-05-2026
                         'EndIf
                    End If
                    agregarNota = AGREGAR
                    menuMouse = 0
                    nota=0
                    DUR=0
                    lockip=2
                    
                    
               End If
               
               
               If MultiKey(SC_CONTROL) And MultiKey(SC_N)  Then 'modificar con nombre de nota
                    If COMEDIT<>LECTURA Then
                         COMEDIT=SOLO_MODIFICACION
                    End If
                    
                    nota=0
                    
                    agregarNota= AGREGAR
                    menuMouse = 0
                    DUR=0
                    trasponer=0
                    curpos= Int((mousex - gap1)/anchofig)
                    parametros=0
                    lockip=1

           ''' NO ES ESTO cambiadur = 1 ' CTRL-N DEJODE FUNCIONAR VEMOS SI SE ARREGLA CON ESTO   


               End If
               
               
               If MultiKey(SC_CONTROL) And MultiKey(SC_P)   Then 'PARAR cursor MEJOR CON MOUSE ?
                    'vuelve a COMEDIT=ENTRADA_NOTAS PUES ES UN SOLO PASO ATRAS
                    cierroedit= 0
                    trabaspace=0
                    If COMEDIT<>LECTURA Then
                         COMEDIT=ENTRADA_NOTAS
                    End If
                    agregarNota = AGREGAR
                    menuMouse = 0
                    trasponer=0
                    nota=0
                    DUR=0
                    lockip=2
                    cierroedit= 0
                    cierroedit= 0
                    '''terminar=NO_TERMINAR_BARRE_PANTALLA : Parar_De_Dibujar=NO
                    arrancarpantalla()
               End If
               
               If MultiKey(SC_LSHIFT) And MultiKey(SC_V)   Then ' ver parametros SIEMPRE ,,,roll durente play
                    'ver parametros durante play
                    ' If play=SI Or playb=SI Or Cplay=SI Then
                    VerMenu=SI
                    menuNew= PARAMETROS_ROLL
                    '  EndIf
                    Exit Do
               End If
               If MultiKey (SC_ALT) And MultiKey (SC_V) And s15=0 Then ''MOVER toda la secuencia hacia adelante o atras con las flechas
                   Print #1,"habilita moverSecuenciaUnaDuracionPulsada () "
                   moverSecuenciaUnaDuracionPulsada (S15)      
                   s15=1  
               Else
                   If s15=1 Then
                     moverSecuenciaUnaDuracionPulsada (S15)
                   EndIf  
               EndIf 
               If MultiKey(SC_CONTROL) And MultiKey(SC_T) And superposicion=0 Then
                    ' en la GUI no se puede poner no funciona hace un error se vuelve loco que lo pario jajaja
                    
                    menuOldStr="[NUMTRAK]"
                    thread3= ThreadCall EntrarTeclado()
                    ThreadWait thread3
                    superposicion=SI
                    VerTrack(Track(), numtk)
                    
               End If
               
               If (CPlay=SI Or Playb=SI Or Play=SI ) And MultiKey (SC_P) Then ''' Or MouseButtons And 1) Then
'' CON MOUSE QUEDA DEMASIADO SENCIBLE AL MOVER E LMOUSE YA CORTA EL PLAY,,
                    metronomo_si=0
                    terminar_metronomo=SI
                    disparo=0
                    Sleep 1 ' para que tome el terminar_metronomo ¿?
''                    If COMEDIT=LECTURA   Then
''                         If CPlay=SI Or Playb=SI Or Play=SI Then
                              PARAR_PLAY_MANUAL=SI ' DETIENE EL PLAY VEREMOS
                              PARAR_PLAY_EJEC=SI
                              Cplay=NO::Playb=NO:Play=NO:playEj=NO
                              ubionline=0
                              trabaspace=0
                              Sleep 2
                              playloop=NO:playloop2=NO
                              s5=2 ' el loop necesita menos cpu se libera
                              trasponer=0
                              '' Print #1,"TOPE "; TOPE
                              Parar_De_Dibujar=NO
                              If Tope > 0 Then
                                   For i3 As Integer  = 1 To Tope
                                        portsal=CInt(pmTk(i3).portout)
                                        alloff(pmTk(i3).canalsalida,portsal)
                                        allSoundoff( pmTk(i3).canalsalida, portsal )
                                   Next i3
                              End If
                              Sleep 1
                              If TopeEjec > 0 Then
                                   For i3 As Integer  = 1 To TopeEjec
                                        portsal=CInt(pmEj(i3).portout)
                                        alloff(pmEj(i3).canalsalida,portsal)
                                        allSoundoff( pmEj(i3).canalsalida, portsal )
                                   Next i3
                              End If
                              Sleep 2
                              ' cada vez que hago detech cancela no usar nuncas adetach solo en la salida
                              STARTMIDI=0
                              If instancia=ARG7_NOMBRECANCION Or instancia= ARG107_FICTICIO Or instancia < ARG3_TITU Then
                              Else ''esta levantada la ventana hwndC > 0, al inicio hwndC = 0 pero si hay ventana es >0
                                   ' tratmos queno funcione es batch sin ventana de control
                                   If CANCIONCARGADA = TRUE  And ubiroll=0 And ubirtk=0 And hwnd=0 Then
                                        SetGadgetstate(BTN_ROLL_EJECUTAR,BTN_LIBERADO)
                                        SetGadgetstate(BTN_MIDI_EJECUTAR,BTN_LIBERADO)
                                   End If
                              End If
''                         End If
''                    End If
                    terminar_metronomo=SI
                    Exit Do
               End If
               
               If  MultiKey (SC_N) Then  ' ver parametros arriba en el grafico CONMUTAR ENTRE 0 Y 1
                    Sleep 200
                    If parametros=2 Then
                         If s9=0  Then
                              s9=1
                              parametros=0
                         End If
                         Exit Do
                    End If
                    
                    If parametros=1 Then
                         If s9=0  Then
                              s9=1
                              parametros=2
                         End If
                         Exit Do
                    End If
                    If parametros = 0  Then
                         If s9=0  Then
                              s9=1
                              parametros=1
                         End If
                         Exit Do
                    End If
                    
                    
                    
               End If
               
               If MultiKey(SC_PLUS) Then  '13 , ligadura
                    mas=1
                    Exit Do
               End If
               
               If  MultiKey(SC_CONTROL) And  MultiKey(SC_MINUS) Then
                    'ACHICAR LA PANTALLA HORIZONTALMENTE COMO LO HACEMOS
                    'DEBO ACHICAR LA SEPARACION DE LOS ELEMENTOS
                    anchofig=anchofig-anchofig/10
                    Exit Do
               End If
               If  MultiKey(SC_CONTROL) And  MultiKey(SC_KEYPADPLUS) Then
                    'AGRANDAR LA PANTALLA HORIZONTALMENTE COMO LO HACEMOS
                    'DEBO ACHICAR LA SEPARACION DE LOS ELEMENTOS
                    anchofig=anchofig+anchofig/10
                    Exit Do
               End If
               
               'If  MultiKey(SC_KEYPADPLUS) Then '78
               
               '   Dim As Integer w,h
               '   h=ALTO
               '   ALTO = ALTO + inc_Penta
               '   If ALTO >= altoInicial - 1  Then
               '    ALTO = altoInicial  - 1
               '   EndIf
               '   MoveWindow( hWnd , X0, (Y0+ALTO-h)\2, ANCHO - mxold,ALTO, TRUE )
               
               ' Exit Do
               
               'EndIf
               
               'If  MultiKey(SC_MINUS)  Then
               '   h=ALTO
               '   ScreenControl GET_WINDOW_POS, x0, y0
               '   ALTO = ALTO - inc_Penta
               '   If ALTO <= ALTO * 0.3 Then
               '    ALTO =  ALTO * 0.3
               '   EndIf
               '    ScreenControl(fb.GET_WINDOW_HANDLE,IhWnd)
               '    Dim As hWnd hwnd = Cast(hwnd,IhWnd)
               '     MoveWindow( hWnd , X0 , (Y0+h-ALTO)\2, ANCHO - mxold,ALTO, TRUE )
               
               '    Exit Do
               
               'EndIf
               
               If MultiKey(SC_ALT) And MultiKey (SC_RIGHT) Then     '' mover pantalla a derecha en cualquier modo edicion aun CTRL-M
                         posicion=posicion + NroCol/100
                         If posicion > MaxPos Then
                              posicion = MaxPos
                         End If
                         posishow=posicion
               End If
               
               If MultiKey(SC_ALT) And MultiKey (SC_LEFT)   Then '' mover pantalla a derecha en cualquier modo edicion aun CTRL-M
                         posicion=posicion - NroCol/100
                         If posicion < 1 Then
                              posicion = 1
                         End If
                         posishow=posicion
               End If
               
               
               ' UNA NEGRA SON PPQN, CORCHEA PPQN/2, SEMICORCHEA PPQN/4, FUSA 12, NOS MOVEMOS CON FUSA EN TICKS00
               If MultiKey(SC_CONTROL) And lockhoriz=0 Then
                    If MultiKey (SC_RIGHT) Then
                         If COMEDIT=LECTURA Then
                              posicion=posicion + 24 ' UNA corchea ''NroCol*2
                              If posicion > MaxPos Then
                                   posicion = MaxPos
                              End If
                              posishow=posicion
                              lockhoriz=1
                              Exit Do
                         Else
                              curpos= curpos + 24 ' mueve cursor cuando Roll se detiene (posicion)
                              If curpos > NroCol  Then
                                   curpos = NroCol
                              End If
                         End If
                         Sleep 100
                    End If
               End If
               
               If MultiKey(SC_LSHIFT) And MultiKey(SC_RIGHT) Then
                    ' AVANZAR DE ONOFF=2 A OTRO POSTERIOR o un onoff=1  o un 190
                    'Print #1,"AVANZA O NO AVANZA AL ONOFF2 ?"
                    Dim As Integer  x1, y1, xdesde, xllegada
                    ' salta en onoff=2 onoff=1 o dur=190 para ver los errores escondidos
                    If S8=0 Then
                         S8=1
                         If COMEDIT=LECTURA Then
                              xdesde=posicion
                         Else
                              xdesde=curpos +1
                         End If
                         
                         For x1= xdesde +1 To MaxPos
                              For y1 = NB To NA-13
                                   If Roll.trk(x1, y1).onoff = 2 Or Roll.trk(x1, y1).onoff = 1 Or Roll.trk(x1, y1).dur = 190 Then
                                        xllegada=x1
                                        onoff=2   ' parametro a mostrar
                                        ''Print #1,"AVANZAO AL ONOFF2 "
                                        Exit For,For
                                   Else
                                        onoff=0
                                   End If
                              Next y1
                         Next x1
                         If COMEDIT=LECTURA Then
                              posicion=xllegada
                         Else
                              curpos=xllegada - 1
                              If curpos > Maxpos Then
                                   curpos = MaxPos
                              End If
                         End If
                         GetMouse mouseX, mouseY, , MouseButtons
                         menu(c,cm, posicion,menuNro, Roll,ubiroll,ubirtk)
                    End If
                    Exit Do
               End If
               
               
               If MultiKey(SC_CONTROL) And lockhoriz=0 Then
                    If  MultiKey (SC_LEFT) Then
                         If COMEDIT=LECTURA Then
                              posicion=posicion - 24' UNA corchea ''NroCol*2
                              If posicion < 1 Then
                                   posicion = 1
                              End If
                              posishow=posicion
                              lockhoriz=1
                              Exit Do
                         Else
                              curpos= curpos - 24 ' mueve cursor cuando Roll se detiene (posicion)
                              If curpos > NroCol  Then
                                   curpos = NroCol
                              End If
                              
                         End If
                         Sleep 100
                    End If
               End If
               '''RECETA el codigo de LAS TECLAS COMPUESTAS de Multikey DEBEN ESTAR ANTES DEL codigo de las SIMPLES!!!!
               'hagamos esto para cursor tambien...
               If MultiKey(SC_LSHIFT) And MultiKey(SC_LEFT) Then
                    ' RETROCEDER A IZQ DE ONOFF=2 A OTRO ONOFF=2 ANTERIOR !!!
                    Dim As Integer  x1, y1, xdesde, xllegada
                    If S8=0 Then
                         S8=1
                         If COMEDIT=LECTURA Then
                              xdesde=posicion
                         Else
                              xdesde=curpos
                         End If
                         
                         For x1= xdesde-1 To 1 Step -1
                              For y1 = NB To NA-13
                                   If Roll.trk(x1, y1).onoff = 2 Or Roll.trk(x1, y1).onoff = 1 Or Roll.trk(x1, y1).dur = 190 Then
                                        onoff=2 ' parametro a mostrar
                                        xllegada=x1
                                        Exit For,For
                                   Else
                                        onoff=0
                                   End If
                              Next y1
                         Next x1
                         If COMEDIT=LECTURA Then
                              posicion=xllegada
                         Else
                              curpos=xllegada -1
                              If curpos < 0 Then
                                   curpos = 0
                              End If
                         End If
                         GetMouse mouseX, mouseY, , MouseButtons
                         menu(c,cm, posicion,menuNro, Roll,ubiroll,ubirtk)
                    End If
                    Exit Do
               End If
               
               
               
               If MultiKey(SC_ALT) And MultiKey(SC_F12) Then
                    
               End If
               If MultiKey(SC_ALT) And MultiKey(SC_F11) Then
                    
               End If
               
               
               ' 03-02-2022 screen event me pone con su 80 trasponer=1 hace una asignacion !!!
               If MultiKey(SC_DOWN)  Then  ' el screenevent me pone trasponer en 1 la puta e.scancode = 80 Then  ' <===== SC_DOWN pulso
                    ''Print #1,"trasponer, SelGrupoNotaT, indicePosOld, indicePosUltimaGrupo "; trasponer, SelGrupoNotaT, indicePosOld, indicePosUltimaGrupo
                    deltaz=1
                    ''' Print #1,"MultiKey (SC_DOWN) , trasponer = ",trasponer
                    If trasponer=0 Then
                         indXjreset=0
                    End If
                    ' lareponemos
                    ' volver a ajustar el semitono ultimo de roll restando 12
                    If s7=0  And indXjreset > 0 Then
                         s7=1
                         Dim  As Integer i3=0
                         
                         For i3=1 To indXjreset
                              If  Xjreset(i3,1) > 0 And Xjreset(i3,2) > 0 Then ' se repone la marca
                                   Roll.trk(Xjreset(i3,1),Xjreset(i3,2)).nota =  Roll.trk(Xjreset(i3,1),Xjreset(i3,2)).nota + 12
                              End If
                         Next i3
                         indXjresetOld=indXjreset
                         indXjreset=0
                         Exit Do
                    End If
                    ' TRASPONER 3 SIGNIFICA SOLO QUE SE DIO CTRL-O (incluye trasponer una nota sola)
                    If trasponer=3 Or (trasponer=1 Or trasponer=2 )And SelGrupoNotaT=2 And indicePosOld=0 And  indicePosUltimaGrupo=0 Then
                         '   Print #1,"0 pulso down screenevent TRASPONER con multikey!"
                         '' trasponer=3 completo ctrl-o
                         ' ahora debo separar trasponer por zona y por grupo
                         If s6=0  Then
                              s6=1
                                 Print #1," multikey down USANDO trasponerRoll ( -1,Roll,encancion) "
                              trasponerRoll ( -1,Roll,encancion)
                         End If
                         While InKey <> "": Wend
                         Exit Do
                    End If
                    If  (trasponer=1 Or trasponer=2) And SelGrupoNotaT=2 And indicePosOld >0  And  indicePosUltimaGrupo > 0 Then
                          Print #1," multikey down  TRASPONER USA trasponerGrupo ( -1, Roll,encancion, indicePosOld, indicePosUltimaGrupo )"
                         If s6=0  Then
                              s6=1
                              '   Print #1," DOWN USA trasponerGrupo "
                              trasponerGrupo ( -1, Roll,encancion, indicePosOld, indicePosUltimaGrupo )
                         End If
                         Exit Do
                    End If

                    '    If SelGrupoNota=2 Then
                    '       SelGrupoNota=4
                    '    EndIf
                    If (COMEDIT=LECTURA Or COMEDIT=ENTRADA_NOTAS)  And trasponer=0 Then
                         If s1=0 Then
                              s1=1
                              'print #1,"pulso down screenevent"
                              BordeSupRoll = BordeSupRoll -  inc_Penta
                         End If
                         If BordeSupRoll <= - AltoInicial * 2.8  Then
                              BordeSupRoll =  - AltoInicial * 2.8
                         End If
                         ''While InKey <> "": Wend 11-06-2026
                         Exit Do
                    End If
                    If COMEDIT=MODIFICACION_INSERCION  Or COMEDIT=MODIFICACION_COLUMNA And trasponer= 0 Then 'ctrl-m o ctrl-o, ctrl-n no
                         notacur = notacur + 1
                         If notacur > 12 Then
                              notacur=1
                         End If
                         cambiadur=0
                         Sleep 50
                         Exit Do
                    End If
                    
                    
               End If
               
               If MultiKey (SC_UP)  Then
                    deltaz=1
                    '''Print #1,"MultiKey (SC_UP) , trasponer = ",trasponer
                    If trasponer=0 Then
                         indXjreset=0
                    End If
                    
                    If s8=0  And indXjreset > 0 Then
                         s8=1
                         
                         Dim  As Integer i3=0
                         For i3=1 To indXjreset
                              If  Xjreset(i3,1) > 0 And Xjreset(i3,2) > 0 Then ' se repone la marca
                                   Roll.trk(Xjreset(i3,1),Xjreset(i3,2)).nota =  Roll.trk(Xjreset(i3,1),Xjreset(i3,2)).nota + 12
                              End If
                         Next i3
                         indXjresetOld=indXjreset
                         indXjreset=0
                         Exit Do
                    End If
                    
                    ''''Print #1,"trasponer, SelGrupoNotaT, indicePosOld, indicePosUltimaGrupo "; trasponer, SelGrupoNotaT, indicePosOld, indicePosUltimaGrupo
                    ' CON TRASPONER=3 SIGNIFICA SE DIO CTRL-O
                    If trasponer=3 or (trasponer=1 Or trasponer=2) And SelGrupoNotaT=2 And indicePosOld=0 And  indicePosUltimaGrupo=0 Then
                         If s6=0  Then
                              s6=1
                                Print #1," multikey UP USA trasponerRoll "
                              trasponerRoll ( 1,Roll,encancion)
                         End If
                         SelGrupoNotaT=0
                         While InKey <> "": Wend
                         Exit Do
                    End If
                    If  (trasponer = 1 Or trasponer=2) And SelGrupoNotaT=2 And indicePosOld> 0 And  indicePosUltimaGrupo >0 Then
                         If s6=0  Then
                              s6=1
                                 Print #1," multikey UP USA trasponerGrupo "
                              trasponerGrupo (  1, Roll,encancion, indicePosOld, indicePosUltimaGrupo )
                              SelGrupoNotaT=2
                         End If
                         While InKey <> "": Wend
                         Exit Do
                    End If
                    
                    If (COMEDIT=LECTURA Or COMEDIT=ENTRADA_NOTAS)  And trasponer=0 Then
                         If s12=0 Then
                              s12=1
                              'print #1,"pulso UP r 1 inc_penta"
                              BordeSupRoll = BordeSupRoll +   inc_Penta
                         End If
                         If BordeSupRoll >= AltoInicial * 0.5  Then
                              BordeSupRoll =  AltoInicial * 0.5
                         End If
                         ''While InKey <> "": Wend 11-06-2026
                         Exit Do
                    End If
                    If COMEDIT=MODIFICACION_INSERCION Or COMEDIT=MODIFICACION_COLUMNA And trasponer= 0 Then ' no se usa con ctrl-n,pero si en ctrl-m 1 y ctrl-o 3 futuro columna
                         notacur=notacur-1
                         If notacur < 1 Then
                              notacur=12
                         End If
                         cambiadur=0
                         Sleep 50
                         ''While InKey <> "": Wend ''11-05-2026
                         Exit Do
                    End If
                    
               End If
               '   escala = escala - 0.1
               
               'If  mouseY < 50  And MultiKey(SC_RIGHT)   Then ' <======== RIGHT
               ' seleccion de menu, mouse sobre cinta + teclas
               '     menuNro=menuNro+1
               '    If menuNro > 11 Then ' 28-08-2021
               '      menuNro=0
               '      menuNew=0
               '    EndIf
               '    menuNew=menuNro
               '    Sleep 500
               '    Exit Do
               'EndIf
               
               'kNroCol cantidad scroll de NrocOL)
               '   escala = escala + 0.1
               '  <========== LEFT
               'If  mouseY < 50 And MultiKey(SC_LEFT) Then  ' seleccion de menu
               ' menuNro=menuNro - 1
               ' menuNew=menuNro
               ' If menuNro < 0 Then
               '  menuNro=11  ' 28-08-2021
               '  menuNew=11
               ' EndIf
               ' Sleep 500
               ' Exit Do
               'EndIf
               
               If MultiKey(SC_Y) Then
                    ResizeWindow(hwnd,,ALTO*3/5,,ALTO/5) 'OK
               End If
               
               'If MultiKey (SC_F2)  And lockfont=0 Then
               '
               '   anchofig=anchofig - anchofig/10
               '   gap1= anchofig * 6  ' porque tanto era 20
               '   gap1 = gap1 + 1
               '   gap2= (914 * gap1) /1000 ' 74 default
               '   gap3= (519 * gap1) /1000 ' 42 default'
               '
               '
               '  NroCol =  (MaxPos / anchofig ) + 4
               '
               '   lockfont=1
               '   nanchofig=anchofig
               '   ANCHO3div4 = ANCHO *3 / 4
               '  Exit Do
               'EndIf
               
               'If MultiKey (SC_F3)  And lockfont=0 Then
               '   anchofig=anchofig + anchofig/10
               '   gap1= anchofig * 6 ' era porque tanto 20 '81 default
               '   gap1=gap1 - 1
               '   gap2= (914 * gap1) /1000 ' 74 default
               '   gap3= (519 * gap1) /1000 ' 42 default
               '
               '   NroCol =  (MaxPos / anchofig ) + 4
               '   lockfont=1
               '   nanchofig=anchofig
               '   ANCHO3div4 = ANCHO *3 / 4
               ' Exit Do
               'EndIf
               '----------
               ' SIZE ANCHO F5
               ' F5 SCANCODE 63 , F6 64
               ' CAIRO TIENE UNA FUNCION DE ESCALA QUE LA DESCARTE VOLVER A VER ESO NO ME VOY A COMPLICAR
''////////////////////////////////////////////////////////////////////////////////////////
'''F5 LA USARE PARA VER SI PUEDO MOVER UNA NOTA LIBREMENTE A CUALQUIER LADO
''/////////////////////////////////////////////////////////////////////////
               ''estoyEnOctava  =1 + (PianoNota -12 + nsE)/13

               If MultiKey (SC_DELETE) And MultiKey(SC_F5) Then ''borra todo Nota compelta,fin de secuencia o fin de nota aislada
                  borrar=0 ' PARA QUE NO EJECUTE EL OTRO COMANDO BORRAR=0 AND DELETE
                  BORRARNOTALIBREMENTE=1 'ok hay que pulsar bir delete+f5
Print #1, "SE AJUSTA BORRARNOTALIBREMENTE=1 "
                  MouseButtons=0 'ok luego cada nota elegida con click izq sonara y se borrara
               EndIf

               If  MultiKey(SC_CONTROL) And MultiKey (SC_F5)   Then
                    MOVERNOTALIBREYBORRAR=1 '' ok COPIAR Y BORRAR ORIGINAL
                     MouseButtons=0 '' dar ctrl+f5 y luego click izq sobre nota
                    
               End If
               If  MultiKey(SC_ALT) And MultiKey (SC_F5)   Then
                    ENTRARNOTASLIBREMENTE=1 ' ok pulsar duracion luego alt-f5 y luego click izquierdo
                     MouseButtons=0         ' puede pulsarse la duracion despues de alt-f5
                     '''dur1=99
               End If

               If  MultiKey (SC_F5)   Then ' ok COPIAR SIN BORRAR ORIGINAL
                    MOVERNOTALIBRE=1       ' f5 y luego clic kizq sobre nota dejar sonar toda la duracion
                     MouseButtons=0        ' ubicarse en nueva posicon y dar click derecho 
                    
               End If
               If MOVERNOTALIBRE=1  Or MOVERNOTALIBREYBORRAR=1  Or ENTRARNOTASLIBREMENTE=1 Or BORRARNOTALIBREMENTE=1 Then
                  Static As Integer lcurpos , lnotacur, lonoff,lvol,lpan,lpb,ldur 
                  Static As Integer guardax, guarday,dur1
  ''Print #1,"BORRARNOTALIBREMENTE=1 dur1,estoyEnOctava ",dur1,estoyEnOctava
                    If dur1=0 And MouseButtons = 1 and estoyEnOctava < 90 Then
  Print #1,"If dur1=0 And MouseButtons = 1 and estoyEnOctava < 90  "

                       nR= PianoNota + SumarnR(nR)
                       lnotacur=nsE     
                       TocarNotaSeleccionada (lcurpos, lnotacur, dur1 )
'' lnotacur es el nR hay que pasarlo a semitono para las formulas de abajo
                       
                        Print #1,"=> lnotacur dur1 ";lnotacur, dur1
                       indicePos= lcurpos + posishow
             Print #1,"lcurpos posishow indicePos ";lcurpos, posishow, indicePos
                       'fileflush(-1) 
                       If estoyEnOctava < 90 And dur1 > 0   Then   '' guardar valores de la nota presionada
                          lonoff = Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).onoff
                    Print #1,"lonoff capturado, nsE "; lonoff, nsE
                          'If dur1=0 Then
                          '   curpos=0: lnotacur=0: lonoff=0:lvol=0:lpan=0:lpb=0:ldur=0: dur1=0
                          'EndIf 
                          lvol   =Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).vol
                          lpan  =Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).pan
                          lpb   = Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).pb
                          ldur  = dur1 
                          If MOVERNOTALIBREYBORRAR=1 Or BORRARNOTALIBREMENTE=1 Then ''BORRAMOS
                             Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).onoff = 0
                             Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).vol    = 0
                             Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).pan   = 0
                             Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).pb     = 0
                             Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).dur    = 0
                             Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).nota   = 181
                             Dim As Integer indicePosoff=indicePos+ DurXTick(dur1) -1
                             Roll.Trk(indicePosoff, (12-lnotacur +(estoyEnOctava -1) * 13)).dur    = 0
                            Print #1,"borrado ! "
                             If BORRARNOTALIBREMENTE=1 Then dur1=0 endif 
                          EndIf   
                          guardax=indicePos:  guarday=lnotacur
                          Exit Do 
                       EndIf
                    EndIf 


                    If (dur1 > 0 Or DUR > 0) And  MouseButtons = 2  And estoyEnOctava < 90  Then

                       If BORRARNOTALIBREMENTE=1 Then
                          Exit Do
                       EndIf  
                       If DUR > 0 Then 
                          dur1=DUR
                          lonoff=2
                          lvol=100
                          lpan=64
                       EndIf 
                       lcurpos= (mousex -gap1)/anchofig
                       If lcurpos + posishow > MaxPos Then
                          Dim resta As Integer
                          resta= lcurpos + posishow -MaxPos
                          Maxpos=MaxPos+ resta*3/2 ' agrandamos la secuencia
                          pmTk(0).MaxPos=Maxpos 
                       EndIf  
                   ''''  lnotacur= -1 + (mousey -Penta_y)/inc_Penta
                    Dim As UByte lnotacur= nsE '''aca es semitono 
                   ''''  lnotacur=11 -nR +  SumarnR (nR - restar(nR) ) * 13 + 1
                       indicePos=lcurpos+posishow
                         Print #1, "lnotacur ";lnotacur 
                         Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).onoff = lonoff
                         Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).vol    = lvol
                         Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).pan   = lpan
                         Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).pb     = lpb
                         Roll.Trk(indicePos, (12-lnotacur +(estoyEnOctava -1) * 13)).dur    = dur1
                        
                         Dim As Integer indicePosoff=indicePos+ DurXTick(dur1) -1
                         Roll.Trk(indicePosoff, (12-lnotacur +(estoyEnOctava -1) * 13)).onoff = 1
                         Roll.Trk(indicePosoff, (12-lnotacur +(estoyEnOctava -1) * 13)).vol    = lvol/2
                         Roll.Trk(indicePosoff, (12-lnotacur +(estoyEnOctava -1) * 13)).dur    = 183
                         Roll.Trk(indicePosoff, (12-lnotacur +(estoyEnOctava -1) * 13)).nota   = 183
                         MOVERNOTALIBRE=0
                         MOVERNOTALIBREYBORRAR=0 
                         ENTRARNOTASLIBREMENTE=0 
                         dur1=0:DUR=0  
                    EndIf 
               EndIf   
               If  MultiKey(SC_8) And MultiKey (SC_F6) Then ''MODIFICAR ONOFF 
                   If  MouseButtons=1 And estoyEnOctava < 90 Then  
                     Dim As Integer notacurF6=nsE, curposF6, durF6
                     Dim As String intervaloTxt, default
                     Dim As UByte onoffF6

                     curposF6= (mousex -gap1)/anchofig
                     If estoyEnOctava < 90 Then    
                       TocarNotaSeleccionada (curposF6, notacurF6, durF6 )
                       If resultado=0 Then 
                          indicePos=curposF6+posishow
                          Print #1, "notacurF6 ";notacurF6 
                     '' entrar ONOFF
                         onoffF6= Roll.Trk(indicePos, (12-notacurF6 +(estoyEnOctava -1) * 13)).onoff
                         default=Str(onoffF6) 
                         intervaloTxt = InputBoxJmg("Ajuste Numerico de ONOFF o " ,"ENTRE UN VALOR DE 1(OFF) O 2(ON) ",default, ES_MULTILINE + ES_AUTOVSCROLL,0   )
                         onoffF6=CUByte(ValInt(intervaloTxt))
                         Roll.Trk(indicePos, (12-notacurF6 +(estoyEnOctava -1) * 13)).onoff=onoffF6
                    ''''  Roll.Trk(indicePosoff, (12-notacurF6 +(estoyEnOctava -1) * 13)).vol = volF6/2
                         S13=0:S14=0 '' PAGUP Y DOWN NO SE PORQUE SE CONGELAN DESPUES DE F6 
                         While InKey<>"":wend  
                         Exit Do
                       EndIf
                     EndIf
                   EndIf 


               EndIf


               If  MultiKey (SC_F6) Then '''Or CAMBIAVOL=1 Then '' CAMBIAR VOLUMEN DE UNA NOTA
                    ''If COMEDIT=LECTURA Then  por ahora no lo limito a lectura
                   
                   If  MouseButtons=1 And estoyEnOctava < 90 Then  
                     Dim As Integer notacurF6=nsE, curposF6, durF6
                     Dim As String intervaloTxt, default
                     Dim As UByte volF6

                     curposF6= (mousex -gap1)/anchofig
                     If estoyEnOctava < 90 Then    
                       TocarNotaSeleccionada (curposF6, notacurF6, durF6 )
                       If resultado=0 Then 
                          '''CAMBIAVOL=1
                          indicePos=curposF6+posishow
                          Print #1, "notacurF6 ";notacurF6 
                     '' entrar volumen
                         volF6= Roll.Trk(indicePos, (12-notacurF6 +(estoyEnOctava -1) * 13)).vol
                         default=Str(volF6) 
                         intervaloTxt = InputBoxJmg("Ajuste Numerico de VOL 64 al medio " ,"ENTRE UN VALOR DE 1 IZQ, A 127 DER ",default, ES_MULTILINE + ES_AUTOVSCROLL,0   )
                         volF6=CUByte(ValInt(intervaloTxt))
                         Roll.Trk(indicePos, (12-notacurF6 +(estoyEnOctava -1) * 13)).vol=volF6
                    ''''  Roll.Trk(indicePosoff, (12-notacurF6 +(estoyEnOctava -1) * 13)).vol = volF6/2
                         S13=0:S14=0 '' PAGUP Y DOWN NO SE PORQUE SE CONGELAN DESPUES DE F6 
                         While InKey<>"":wend  
                         Exit Do
                       EndIf
                     EndIf
                   EndIf 
                   
               End If
               
               If MultiKey(SC_CONTROL) And MultiKey(SC_H)  Then
                    ' muestra   los instrumentos de percucion
                    PerGuia=1
                    Sleep 200
                    Exit Do
               End If
               If MultiKey(SC_CONTROL) And MultiKey(SC_K)   Then
                    PerGuia=0 'vuelve las notas guia
                    Sleep 200
                    Exit Do
               End If
               If MultiKey(SC_RSHIFT) And MultiKey(SC_H)  Then
                    posicionNotasGuia=posicionNotasGuia+12
                    If posicionNotasGuia >ANCHO Then
                       posicionNotasGuia=0
                    EndIf
                    Exit Do
               End If

               If MultiKey(SC_LSHIFT) And MultiKey(SC_G)  Then
                   posicionNotasGuia=posicionNotasGuia-12
                   If posicionNotasGuia< 0 Then
                      posicionNotasGuia=ANCHO - anchofig
                   EndIf
                   Exit Do
               End If
               

               If MultiKey(SC_H) And notaGuia=1   Then ''muestra guia en pantall
                    notaGuia=0
                    Sleep 200
                    Exit Do
               End If
               If MultiKey(SC_K)  And  notaGuia=0  Then
                    notaguia=1 ' borra notas guia de pantalla
                    Sleep 200
                    Exit Do
               End If

               ' PRUEBAS DE GRABACION DEL VECTOR ROLL es sencillo porque grabo todo
               ' o cargo todo,,
               ' https://www.freebasic.net/forum/viewtopic.php?f=2&t=26636&p=246435&hilit=array+load+save#p246435
               ' ===================================
               If MultiKey (SC_F11) Then '  <========= Grabar  Roll Disco  F11
                    'cada posicion tendre 48bits osea 6bytes..
                    ' luego 12000 posiicones si estuviera todo completo serian 9216000 bytes
                    ' y grabo..9mbytes, seria 1 Track,,295 mbytes para 32 tracks
                    '  print #1, "Grabando a disco Roll F11 "
                    If  MessageBox(hWnd,"¿GRABAR ARCHIVO CON F11 ? " ,param.titulo ,4 Or 64) =6 Then
                         Dim As String nombreg
                         If nombre = "" Then
                              nombreg = OpenFileRequester("","","Roll files (*.roll, *.rtk)"+Chr(0) +"*.roll;*.rtk"+Chr(0), OFN_CREATEPROMPT)
                              Sleep 100
                              If nombreg = "" Then
                                   Exit Do
                              Else
                                   nombre=nombreg
                              End If
                         End If
                         
                         '''GrabarRoll()
                         If intentos=0 Then
                              LLAMA_GRABAR_ROLL("",intentos)
                         End If
                         Sleep 1000,1
                         intentos=0
                    Else
                         Exit Do
                    End If
               End If
               ' cargar Roll y MaxPos de disco
               
               If MultiKey(SC_CONTROL) and MultiKey(SC_L)  Then ' <======== load Roll
                    If carga=0 Then
                         CargaArchivo(Roll,0)
                         s5=2 '11-06-2022
                    End If
                    
               End If
               
               If MultiKey(SC_ALT) and MultiKey(SC_L)  Then ' <======== playloop
                    s5=0  ' un play con grafico necesitamas cpu
                    playloop=SI
               End If
               '---UNDO ACORDE - O BORRAR ACORDES, debemos borrar cifrado tambien
               If MultiKey(SC_ALT)  And MultiKey(SC_BACKSPACE) And scan_alt=0  Then '<=== undo acorde
                    'undo de acorde y/o melodia
                    ' esto funciona en Roll hay qu ever que pasa con los tracks....pendiente jjj
                    Dim As Integer ik=0,ij=0,im,pn=1,noti
                    
                    ' undo de acordes hasta 5000 acordes de 12 notas c/u
                    ig=cnt_acor ''ERROR EN 2263 CORREGIDO, ALT BACKSPACE SIN ACORDE
                    If ig<>0 Then ''FIXED SINO REVIENTA EN EL VECTOR DE ABAJO
                       If undo_kant_intervalos(ig) > 0 And ig <= cnt_acor Then
                         '  Print #1,"ig= ",ig
                         '  Print #1," undo_kant_intervalos(ig) ", undo_kant_intervalos(ig)
                         '  Print #1,"cnt_acor",cnt_acor
                         ' borrado de la informacion del cifrado de acorde en la octava mas alta no usada
                         Dim As Integer n0,pnr
                         pnr=undo_acorde(ig,0).pn ' es el indice de Roll nR
                         
                         n0=restar(pnr)+1 ' seria la octava en donde se trabajó
                         ' ergo con ese nro de octava entro a la ultima octava de arriba que no se usa
                         ' y en la linea 90 + en nro de octava esta la info del acorde a borrar..
                         Dim As Integer verticalEnOctavaVacia '  6-4 =2
                         ' 90,91,92,93,95 la default tomara la posicion vertical
                         ' 2) => verticalEnOctavaVacia= vacio + estoyEnOctava - desde
                         ' en un solo paso, linea de la octava libre que contendra la info dela corde:
                         verticalEnOctavaVacia= 12 + (hasta-2)*13 + n0 - desde ' 90 + 6 - 4=92
                         Roll.trk(undo_acorde(ig,0).posn,verticalEnOctavaVacia ).nota = 0
                         Roll.trk(undo_acorde(ig,0).posn,verticalEnOctavaVacia ).dur  = 0
                         
                         
                         ' ----fin borrado informacion de acorde en la octava mas alta no usada....
                         
                         For ik=1 To undo_kant_intervalos(ig)
                              Roll.trk(undo_acorde(ig,ik).posn,undo_acorde(ig,ik).pn).dur=undo_acorde(ig,ik).dur
                              Roll.trk(undo_acorde(ig,ik).posn,undo_acorde(ig,ik).pn).nota =undo_acorde(ig,ik).nota
                              ' Track(ntk).trk(indicePos,1+ik).nota=0
                              ' Track(ntk).trk(indicePos,1+ik).dur=0
                         Next ik
                         
                         ''undo_acorde(cnt_acor,ik).pn =0
                         
                         cnt_acor=cnt_acor-1
                         If cnt_acor=0 Then
                              '   Print "se anulo indices info de undo"
                              ig=0
                         End If
                         scan_alt=1
                         
                         Sleep 200
                       End If
                    EndIf 
                    While InKey <> "": Wend
                    scan_alt=1
                    Exit Do
               Else
                    ''While InKey <> "": Wend 11-06-2026
                    scan_alt=0
                    
               End If
               ' ////////////////// UNDO ACORDE O NOTAS ENTRADAS MELODIA ///////////////
               ' DEBEMOS VER CUANDO BORRAR LOS VALORES GURADADOS, O AL GRABAR, CREO QUE NUNCA DURANTE LA SESION
               If MultiKey(SC_ALT)  And MultiKey(SC_U) And scan_alt=0  Then '<=== undo melodia
                    Dim As Integer ik=0,ij=0,im
                    If mel_undo_k > 0  Then ' borra de a uno desde final  a adelante
                         ik=mel_undo_k
                         ' no hace falta grabar y reponer se supone era nuevo ergo 0,0
                         '   Roll.trk( cmel_undo(ik).posn, mel_undo(ik).columna.pn).dur =mel_undo(ik).columna.dur
                         '   Roll.trk( mel_undo(ik).posn, mel_undo(ik).columna.pn).nota =mel_undo(ik).columna.nota
                         ' volver a ceros el resto de notas
                         ' toda la melodia en track esta en posicion vertical 1 las otras son de acorde
                         ' LO QUE HACE ES EN CADA POSN BORRA TODA LA COLUMNA, TAMBIEN SERVIRIA
                         ' COMO UNDO GENERAL YA QUE AL BARRER TODA LA COLUMNA BARRE ACORDES TAMBIEN
                         ' O SEA SIEMPRE QUE LSO ACORDES INGRESADOS FORMEN PARTE DE LA MELODIA ENTRADA
                         ' BORRARA TODO.
         ' ademas podemos borrar acordes sin borrar melodia si borramos todo menot la linea1 y al reves!!
'' las notas que hagan acorde con la melodia usan otras lineas la nota la da la notapiano no la posicion vertical
'' de track,,hay que ver como se superponen las notas en la linea1 cuando es un tipo arpegio y ver como play
'' cancion la toca..
'' este algoritmo considera que en una melodia las notas nunca estarn en la misma posicion sino seria
'' un acorde por lo tanto si tengo una posicion posn si borro toda la columna se que borro una nota y ninguna
'' otra...sino seria un acorde y si este fuera el caso borraria el acorde completo de un plumazo
'' porque borra toda la columna en una posicion dada, si un acorde esta levbemente corrido sera borrado
'' como melodia..dado esta forma de borrar, en la carga de un arhcivo se puede cargar todo el mel_uno
                         For ij=NB To NA -13' evitamos borrado de controles de acorde 01-02-2022
                              Roll.trk(mel_undo(ik).posn, ij).nota =0
                              Roll.trk(mel_undo(ik).posn, ij).dur  =0
                              Roll.trk(mel_undo(ik).posn, ij).vol  =0
                              Roll.trk(mel_undo(ik).posn, ij).pan  =0
                              Roll.trk(mel_undo(ik).posn, ij).pb  =0
                              Roll.trk(mel_undo(ik).posn, ij).inst =0
                              Roll.trk(mel_undo(ik).posn, ij).onoff =0 ' onoff=2 la nota
                     '' y para onoff 1 su final
                              Roll.Trk(mel_undo(ik).onoff1, ij).onoff=0
                              Roll.Trk(mel_undo(ik).onoff1, ij).dur=0                              
                         Next ij
                         
                         MaxPos=MaxPos-1
                         mel_undo_k=mel_undo_k -1
                         
                         Sleep 200 ''SINO BORRA MUY RAPIDO ASI PODEMOS BORRAR DE A UNA NOTA
                    End If
                    
                    While InKey <> "": Wend
                    scan_alt=1
                    Exit Do
               Else
                    '' While InKey <> "": Wend 11-06-2025
                    scan_alt=0
                    
               End If
               
               
               
               If MultiKey (SC_F12) And abierto=0 Then
                    '''archivo AAAAA-test.TXT
                    
                    abierto=1
                    Dim As Integer i1, i2
                    Dim As String result
                    ' testeo solo en la 1er octva por ahora
                    ' Print #5,
                    Dim As Integer oct1, oct2
                    oct1= 0 + (EstoyEnOctava-1) * 13
                    oct2 = 11 + (EstoyEnOctava-1)*13
                    oct1=NB
                    oct2=NA
                    
                    Print #fk,"vuelco de ARCHIVO COMPELTO ";EstoyEnOctava; " desde ";oct1;" a ";oct2
                    For i1 = 50 To 80 ''Step -1
                         'For i2= 1 To Maxpos
                         For i2= 200 To 300
                              result = Format (Roll.trk(i2, i1).nota,"000")
                              Print #fk,  result;"-";
                         Next i2
                         Print #fk,
                         For i2= 200 To 300
                              result = Format (Roll.trk(i2, i1).dur,"000")
                              Print #fk, result;"-";
                         Next i2
                         Print #fk,
                         For i2= 200 To 300
                              result = Format (Roll.trk(i2, i1).vol,"000")
                              Print #fk, result;"-";
                         Next i2
                         Print #fk,
                         For i2= 200 To 300
                              result = Format (Roll.trk(i2, i1).onoff,"000")
                              Print #fk, result;"-";
                         Next i2
                         
                         
                         Print #fk,
                         Print #fk, String (8,"*")
                    Next i1
                    While Inkey <> "": Wend
                    
                    Sleep 150
                    Print #fk,"fin >>>>>>>>>>> "
                    Close fk
               End If
               
               If MultiKey (SC_F9) And lockfont=0 Then
                    font = font - 0.25
                    If font < 5 And font >0  Then
                         font=5
                         DUR => 0
                         curpos =>1
                    End If
                    
                    lockfont=1
                    Exit Do
               End If
               
               If MultiKey (SC_F10) And lockfont=0 Then
                    font = font + 0.25
                    If font > 50 Then
                         font=50 ' pisa la 1er duracion mas de ahi....
                    End If
                    
                    lockfont=1
                    Exit Do
               End If
               
               If  CerrarGraficodesdeCtrl =1 Then ''esta funciona antes e impide la pregunta al usuario 
                    eventM=eventrbdown ' por si selecciono algo en lista pistas y quedo el loop de menu popup
                    ' va a usar sc_p para para r el play y vuelve
                    
                    terminar=NO_TERMINAR_CON_DATOS_CARGADOS
                    terminar=NO_TERMINAR_CON_DATOS_CARGADOS
                    CerrarGraficodesdeCtrl =2
                    If teclado=1 Then ' detenemos los midi in
                         cancel_callback(midiin(pmTk(ntk).portin ))
                         Dim k1 As Integer
                         k1=pmTk(ntk).portout
                         alloff( pmTk(ntk).canalsalida,k1 )
                         listoutAbierto(k1)=0
                         close_port midiout(k1)
                         out_free(midiout(k1))
                         
                    End If
                    
                    Screen 0 ''', , ,  GFX_SCREEN_EXIT '' &h80000000
                    ''https://www.freebasic.net/forum/viewtopic.php?t=26963
                    Exit Sub
                    
               End If
               
               '6pt        8px      0.5em      50%
               '7pt         9px      0.55em      55%
               '7.5pt      10px      0.625em      62.5%
               '8pt        11px      0.7em      70%
               '9pt        12px      0.75em      75%
               '10pt      13px      0.8em      80%
               '10.5pt      14px      0.875em      87.5%
               '11pt      15px      0.95em      95%
               '12pt      16px      1em      100%
               '13pt      17px      1.05em      105%
               '13.5pt      18px      1.125em      112.5%
               '14pt      19px      1.2em      120%
               '14.5pt      20px      1.25em      125%
               '15pt      21px      1.3em      130%
               '16pt      22px      1.4em      140%
               '17pt      23px      1.45em      145%
               '18pt      24px      1.5em      150%
               '20pt      26px      1.6em      160%
               '22pt      29px      1.8em      180%
               '24pt      32px      2em      200%
               '26pt      35px      2.2em      220%
               '27pt      36px      2.25em      225%
               '28pt      37px      2.3em      230%
               '29pt      38px      2.35em      235%
               '30pt      40px      2.45em      245%
               '32pt      42px      2.55em      255%
               '34pt      45px      2.75em      275%
               '36pt      48px  3em         300%
               'px     1/96 of 1 inch (96px = 1 inch)     font-size: 12px
               'pt     1/72 of 1 inch (72pt = 1 inch)     font-size: 12pt;
               
               If MultiKey(SC_CONTROL) And MultiKey(SC_F4)  Or CerrarGraficodesdeCtrl =1 Then
                    ''ACA LOGRAMOS CERRAR LA PANTALLA DE ROLL GRAFICO!!!
                    '' SIN TERMINAR EL PROGRAMA  LO QUE HACE POSIBLE ESTO, es screen 0 en realidad
                    '' NO DESTRUIR NADA Y SEPUEDE VOLVER A USAR
                    '' CERRAMOS EL GRAFICO, PERO EL GRAFICO ES UNICO,,,,
                    ''Print #1,"//////CTRL-F4 PASO POR ACA  DESPUES DE TERMINAR EL PLAY DE CANCION??"
                    If play=SI Or playb=SI Or Cplay=SI Then 'detenemos los play
                         ' MessBox("","(2)Detenga el play primero ")
                         ' SetForegroundWindow(hwnd)
                         '   Terminar=0
                         '   Exit Do
                         PARAR_PLAY_MANUAL=SI
                         PARAR_PLAY_EJEC=SI
                         playloop=NO:playloop2=NO
                         
                    End If
                    
                    
                    Dim As Integer i3
                    
                    If MessageBox(hWnd,"¿CERRAR GRAFICO ? " ,param.titulo ,4 Or 64) =6   Then
                         eventM=eventrbdown ' por si selecciono algo en lista pistas y quedo el loop de menu popup
                         ' va a usar sc_p para para r el play y vuelve
                         
                         terminar=NO_TERMINAR_CON_DATOS_CARGADOS
                         If teclado=1 Then ' detenemos los midi in
                              cancel_callback(midiin(pmTk(ntk).portin ))
                              Dim k1 As Integer
                              k1=pmTk(ntk).portout
                              alloff( pmTk(ntk).canalsalida,k1 )
                              listoutAbierto(k1)=0
                              close_port midiout(k1)
                              out_free(midiout(k1))
                              
                         End If
                         
                         FileFlush (-1)
                         
                         Screen 0 ''', , ,  GFX_SCREEN_EXIT '' &h80000000
                         ''https://www.freebasic.net/forum/viewtopic.php?t=26963
                         If ubirtk =2 Or ubiroll = 2 Then
                              salir()
                              Kill ROLLDIR+"procesos.txt"
                              Close
                              End 0 ''31-03-25 si entro por linea de comando es 2
                         End If
                         If MaxPos > 2 Then
                              abrirRoll=REABRIR_ROLL_CON_DATOS_CARGADOS
                              Terminar=NO_TERMINAR_CON_DATOS_CARGADOS
                         Else
                              abrirRoll=NO_CARGAR
                              reiniciar=1
                         End If
                         Exit Sub
                         
                    Else
                         Terminar=NO_TERMINAR_BARRE_PANTALLA
                         Exit Do ' 06-05-2024
                    End If
               End If
               
               '--------------------------------------
               If MultiKey(SC_ESCAPE) Or  Terminar=TERMINAR_POR_ESCAPE Then
                    If play=SI Or playb=SI Or Cplay=SI Then
                         If PARAR_PLAY_MANUAL=NO Or  PARAR_PLAY_EJEC=NO THEN
                              PARAR_PLAY_MANUAL=SI
                              PARAR_PLAY_EJEC=SI
                              playloop=NO:playloop2=NO
                              terminar_metronomo=0
                              Sleep 100
                              Exit Do
                         End If
                    End If
                    Sleep 5
                    
                    If terminar=NO_TERMINAR_BARRE_PANTALLA And (play=SI Or playb=SI Or Cplay=SI)   Then 'detenemos los play
                         MessBox("DETENCION DE PLAY ","Deteniendo play pulse Aceptar y luego escape de nuevo ",MB_OK )
                         If play=SI Or playb=SI Or Cplay=SI Then
                              PARAR_PLAY_MANUAL=SI
                              PARAR_PLAY_EJEC=SI
                              playloop=NO:playloop2=NO
                              mensajeEstado="Si no ve la ventana de dialogo busquela y pulse Aceptar"
                         End If
                         TERMINAR=NO_TERMINAR_CON_DATOS_CARGADOS '3
                         Exit Do  ' REINICIO DETENIENDO LOS PLAY Y AL PULSAR OTRO ESCAPE ENTRA EL DIALOGO
                    End If
                    If terminar=TERMINAR_POR_ESCAPE Then
                         salir()
                         Kill ROLLDIR+"procesos.txt"
                         Close
                         End 0
                    Else
                         If  MessageBox(hWnd,"¿TERMINA PROGRAMA ROLLMUSIC ? " ,param.titulo ,4 Or 64) =6 Then
                              salir()
                              Kill ROLLDIR+"procesos.txt"
                              Close
                              End 0
                         Else
                              Terminar=NO_TERMINAR_BARRE_PANTALLA
                              Exit Do ' 06-05-2024
                         End If
                    End If
               End If
               
               
               ' AYUDA =============ESPACIOS MANEJO ===================================
               ' repetir espacios con barra+ALTGRAF..luego la nota correspondiente
               '================================================================
              ' If MultiKey(SC_ALTGR) Then ' FIJA ESPACIOS REPETIDOS HASTA NUEVA PULSO
              '      fijarEspacio = 99
              '      ' fijar para muchso espacios
              ' End If
               '--
               
               ' ============== E S P A C I O ========
               If MultiKey(SC_SPACE) And trabaspace=0   Then 'barra espacio
                    trabaspace=1
                    Print #1," COMEDIT en space play ???",comedit
                    If COMEDIT<>LECTURA And MouseButtons And 1 Then
                         Print #1,"ENTRA POR COMEDIT<>LECTURA y mouse ???"
                         espacio = 1
                         DUR=0
                         nota=notacur ''nsE 10-05-2021 00:06 probar de nuevo
                         If COMEDIT=MODIFICACION_INSERCION Then  ' ctrl-n
                              agregarNota = NO_AGREGAR
                         End If
                         Exit Do
                    End If
                    If  (COMEDIT<>LECTURA ) Then
                         Print #1,"ajusta intervalo "
                         pasozona1 = posishow
                         pasozona2 = posishow + ANCHO
                         If pasoZona2 > Maxpos Then
                              pasoZona2= MAxpos
                         End If
                         
                    End If
                    ' Print #1,"playb  Cplay MaxPos CANCIONCARGADA ", playb,  Cplay, MaxPos,CANCIONCARGADA
                    If (playb = NO  Or Cplay=NO )And (MaxPos> 2  Or Maxgrb > 2) Then ' 23-02-22 ningun play
                         '''If playb = NO And play=NO And Cplay=NO And MaxPos > 1 Then ' 23-02-22 ningun play
                         
                         
                         '------------------------------------------------------------------
                         '     Print #1,"ENTRA POR COMEDIT=LECTURA a play "
                         GrabarPenta=0
                         naco=0:naco2=0
                         '' Print #1,"====> INSTANCIA ";INSTANCIA
                         If INSTANCIA = ARG7_NOMBRECANCION Or instancia= ARG107_FICTICIO Or instancia <= ARG4_INSTRU  Then '04-10-2025
                         Else
                              ' SetGadgetstate(BTN_ROLL_GRABAR_MIDI,0) ' 10-04-2022 DE  VENTANA CTROL
                              ''''  SetGadgetstate(15,0) ' 20-02-2025 que pasa no reemplaza bien el numero ? raro
                         End If
                         '   print #1,"SPACE call play"
                         'Print #1,"CANCIONCARGADA  And Cplay  ",CANCIONCARGADA, Cplay
                         If CANCIONCARGADA = TRUE  And CPlay=NO   Then
                              'Print #1,"ENTRO POR PULSO ESPACIO PLAYCANCION",Cplay
                              '----------------------------------------------------------------
                              ' CARGA DE LOS SOLOS
                              '-------ESTA CARGA DEBE ESTAR ANTES DE TODO pero la carga el usuario a voluntad
                              ' TOCA UNA PISTA DE CANCION COMO PISTA DE SOLO NO HABRA RELACION ENTRE LAS MISMAS
                              ' cOMO CON INDICES GLOBALES, LA ELECCION DE QUE PISTA SE TOCARA COMO SOLO ES DINAMICO
                              ' Y SE ELIGE CON CON CHEQUEAR cbxsolo LA 1ER FILA DE CHECKS DE LA IZQUIERDA
                              ' este codigo tocara cancion con o sin solos,,
                              '------------------------------
                              
                              terminar_metronomo=1
                              grabariniciotxt(NombreCancion, CANCION)
                              RecalCompas(ritmo) ''???  todavia no sabe cual es al mayodeberiramover todo aca
                              
                              ''    EndIf
                              Print #1,"LLAMA A  PLAYCANCION"
                              Parar_De_Dibujar=NO
                              s5=NO 'Necesita mas tiempo de cpu
                              
                              If CPlay=NO Then
                                   '' NUNCA USAR StatusBarGadget AL LLAMAR A PLAYCANCION, LAVENTANA DE CONTROL SE CONGELA MAL!!!
                                   ''==> NUNCA USAR -> StatusBarGadget(BARRA_DE_ESTADO,"NO USAR TAB DURANTE PLAY CON MEZCLA DE EJECUCIONES DE TECLADO CON MANUALES, SE CONGELARA LA SECUENCIA" )
                                   '' la cuenta queda dentro del play y no hace falta retrasoMetronomo! 27-04-2026
                                   ''        Dim As Integer im=0
                                   ''        If metronomoPistas_si=3 Then
                                   ''           retrasoMetronomo=retrasoMetronomoCan
                                   ''          For im=1 To 4  ' porquese escucha una solavez???
                                   ''            threadsound = threadCall soundcall
                                   ''            duracion(Timer, (60/tiempoPatron) / FactortiempoPatron)
                                   ''          Next im
                                   ''        EndIf
                                   thread1 = ThreadCall  PlayCancion(Track())
                                   CPlay=SI
                                   '' ACA TAMPOCO UNA MIERDA --->> StatusBarGadget(BARRA_DE_ESTADO,"NO USAR TAB DURANTE PLAY CON MEZCLA DE EJECUCIONES DE TECLADO CON MANUALES, SE CONGELARA LA SECUENCIA" )
                              End If
                              
                              ''    If x1 > 0 Then
                              Do '' LA MEJOR SINCRONIZACION LA GLOBAL STARTMIDI Y CHAU PICHO
                                   ' CUANDO STARTMIDI TIENE VALOR SIGNIFICA QUE PLAYCANCION EMPIEZA A TOCAR Y DEJA QUE
                                   ' ENTRE PLAYUNOSOLO, LA DIFERENCIA  PARECE SER 1.2 mseg!!
                                   ' ENTRA PLAYCANCION   13938.93062174213 como solouno empieza antes porque es mas liviana
                                   '   se le suma 10 mseg a cancion en su entrada aunque se la  dispare antes,,
                                   ' ENTRA UNOSOLO       13938.93141784987  1.2 mseg MAS TARDE!!! (CON 1 MSEG DE RETARDO ENTRE THREAD)
                                   
                                   duracion(Timer,0.0005) ' medio milisegundo
                                   ' CON 0.0001 CANCELA, CON 0.0005 ANDA BIEN..MENOS RIESGO PODRIA SER 0.001 EL MIISEGUNDO
                                   ' PROBAREMOS CON MEDIO MILISEGUNDO POR UN TIEMPO.... KOKITO(PODRIAMOS PONERLO COMO CONFIGURACION ?)
                                   ' LA NOTA MAS CHICA A 60 NEGRAS SON 10 MSEG...A 240  2.5 MSEG,  DE MODO QUE 0.0005 ES LO
                                   ' OPTIMO..
                                   ''Sleep 1
                              Loop While (STARTMIDI=0)
                              ' NOTA:  THREADCALL CON VECTORES INDIZADOS NO FUNCIONA BIEN
                              ' SI USO threadV(I) = ThreadCall PlayUnoSolo(Track(I), I)
                              ' MANDA CUALQUIER COSA EN VEZ DE 3 RECIBE  8 EN VEZ DE 4 RECIBE 11  O CUALQUIER OTRO NUMERO
                              ' SOL OFUNCIONA BIEN HARDCODEANDO LOS ARGUMENTOS
                              
                              For y1 As Integer  =1 To 32
                                   If CheckBox_GetCheck( cbxsolo(y1))= 1   Then
                                        Print #1,"/////////LLAMA A PLAYUNOSOLO y1 ", y1
                                        If CheckBox_GetCheck( cbxnum(y1))= 1 Then
                                             CheckBox_SetCheck(cbxnum(y1),0)  ' corregimos si chequeo un solo no puede estar chequeado como pista normal
                                        End If
                                        Select Case y1
                                        Case 1
                                             threadV(1) = ThreadCall PlayUnoSolo(Track(1), 1)
                                        Case 2
                                             threadV(2) = ThreadCall PlayUnoSolo(Track(2), 2)
                                        Case 3
                                             threadV(3) = ThreadCall PlayUnoSolo(Track(3), 3)
                                        Case 4
                                             threadV(4) = ThreadCall PlayUnoSolo(Track(4), 4)
                                        Case 5
                                             threadV(5) = ThreadCall PlayUnoSolo(Track(5), 5)
                                        Case 6
                                             threadV(6) = ThreadCall PlayUnoSolo(Track(6), 6)
                                        Case 7
                                             threadV(7) = ThreadCall PlayUnoSolo(Track(7), 7)
                                        Case 8
                                             threadV(8) = ThreadCall PlayUnoSolo(Track(8), 8)
                                        Case 9
                                             threadV(9) = ThreadCall PlayUnoSolo(Track(9), 9)
                                        Case 10
                                             threadV(10) = ThreadCall PlayUnoSolo(Track(10), 10)
                                        Case 11
                                             threadV(11) = ThreadCall PlayUnoSolo(Track(11), 11)
                                        Case 12
                                             threadV(12) = ThreadCall PlayUnoSolo(Track(12), 12)
                                        Case 13
                                             threadV(13) = ThreadCall PlayUnoSolo(Track(13), 13)
                                        Case 14
                                             threadV(14) = ThreadCall PlayUnoSolo(Track(14), 14)
                                        Case 15
                                             threadV(15) = ThreadCall PlayUnoSolo(Track(15), 15)
                                        Case 16
                                             threadV(16) = ThreadCall PlayUnoSolo(Track(16), 16)
                                        Case 17
                                             threadV(17) = ThreadCall PlayUnoSolo(Track(17), 17)
                                        Case 18
                                             threadV(18) = ThreadCall PlayUnoSolo(Track(18), 18)
                                        Case 19
                                             threadV(19) = ThreadCall PlayUnoSolo(Track(19), 19)
                                        Case 20
                                             threadV(20) = ThreadCall PlayUnoSolo(Track(20), 20)
                                        Case 21
                                             threadV(21) = ThreadCall PlayUnoSolo(Track(21), 21)
                                        Case 22
                                             threadV(22) = ThreadCall PlayUnoSolo(Track(22), 22)
                                        Case 23
                                             threadV(23) = ThreadCall PlayUnoSolo(Track(23), 23)
                                        Case 24
                                             threadV(24) = ThreadCall PlayUnoSolo(Track(24), 24)
                                        Case 25
                                             threadV(25) = ThreadCall PlayUnoSolo(Track(25), 25)
                                        Case 26
                                             threadV(26) = ThreadCall PlayUnoSolo(Track(26), 26)
                                        Case 27
                                             threadV(27) = ThreadCall PlayUnoSolo(Track(27), 27)
                                        Case 28
                                             threadV(28) = ThreadCall PlayUnoSolo(Track(28), 28)
                                        Case 29
                                             threadV(29) = ThreadCall PlayUnoSolo(Track(29), 29)
                                        Case 30
                                             threadV(30) = ThreadCall PlayUnoSolo(Track(30), 30)
                                        Case 31
                                             threadV(31) = ThreadCall PlayUnoSolo(Track(31), 31)
                                        Case 32
                                             threadV(32) = ThreadCall PlayUnoSolo(Track(32), 32)
                                        End Select
                                   End If
                              Next y1
                         ElseIf   playb=NO And  CANCIONCARGADA = FALSE  Then   ' else de play cancion
                              ' ESTA OPCION NUCA PODRA EJECUTRSE EN PARALELO PORQUE IMPPLICA UN ROLL Y POR ENDE
                              ' LLENARA EL ROLL GRAFICO QUE LA CANCION DE RTK ESTA USANDO
                              Print #1,"llama a playall"
                              s5=NO
                              '' la cuenta queda dentro del play y no hace falta retrasoMetronomo! 27-04-2026
                              ''           Dim As Integer im=0
                              ''           If metronomoPistas_si=3 Then
                              ''           ''  retrasoMetronomo=retrasoMetronomoRoll
                              ''            For im=1 To 4
                              ''              threadsound = threadCall soundcall
                              ''              duracion(Timer, (60/tiempoPatron) / FactortiempoPatron)
                              ''            Next im
                              ''          EndIf
                              terminar_metronomo=1
                              thread2 = ThreadCall  playAll(Roll)
             ''SetThreadPriority(thread2 , THREAD_PRIORITY_HIGHEST)
                              Playb=SI
                              
                         End If
                         If maxgrb > 0 And playEj=NO Then ' para tocar ejecuciones
                              ' PENDIENTE CALCULAR RETARDOS COMO CON SOLOS
                              playEj=SI
                              Print #1,"ENTRO POR PULSO ESPACIO PLAYEJ PLAYTOCAALL"
                              Dim p As Integer Ptr
                              p=@tocatope ' corregido faltaba 05-03-2026
                              threadG = ThreadCall  PlayTocaAll(p)
                         End If
                         menunew=MENU_INICIAL
                         cierroedit= 0
                    End If
                    
                    '''EndIf '' fin comedit=lectura/ or /comedit <> lectura and clickmouse
                    Exit Do
                    
               End If
               
               If MultiKey (SC_Q) Or ResetVariables Then ' con Q se deja de repetir espacios tmbien resetea todo ls banderas de notas
                    'aca puedo hacer unselect case de lo que quiero resettear
                    ''  Select Case Reset
                    If ResetVariables=TRUE Then ResetVariables=FALSE endif
                    If fijarEspacio=99 Then
                         fijarEspacio=0
                    End If
                    If indXjreset >0  Then 'si quedo una marca en la nota > 12 para transponer
                         Dim i3 As Integer
                         ' volver a ajustar el semitono ultimo de roll restando 12
                         For i3=1 To indXjreset
                              Roll.trk(Xjreset(i3,1),Xjreset(i3,2)).nota =  Roll.trk(Xjreset(i3,1),Xjreset(i3,2)).nota - 12
                              Xjreset(i3,1)=0
                              Xjreset(i3,2)=0
                         Next i3
                         indXjreset=0
                         indXjresetOld=0
                    End If
                    
                    
                    If pasoZona1 > 0 Or pasoZona2 >0 Or pasoNota > 0 Or trasponer=1 Then ' hubo una trasposicion
                         correcciondeNotas(Roll) ' para moverZona no se corrige creo por ahora...
                    End If
                    pun=0:silen=0:tres=0:mas=0:vdur=0:vnota=0:trasponer=0:pasoZona1=0:pasoZona2=0:pasoNota=0
                    SelGrupoNota=0:SelGrupoNotaT=0:moverZona=0:copiarZona=0:cifra="":digito="":numero=0:copi=0
                    '''deltaip=0:
                    incWheel=0:lockip=0:playloop=0:s6=0:s1=0:indicePosOld=0 :indicePosUltimaGrupo=0
                    esEjecucion=0:indicePos=0:superposicion=NO:pasoZona1Old=0:MOVERNOTALIBRE=0:MOVERNOTALIBREYBORRAR=0
                    ENTRARNOTASLIBREMENTE=0:BORRARNOTALIBREMENTE=0:CAMBIAVOL=0
                    'anchofig=35
                    'gap1= (anchofig* 2315)/1000  ' 81 default
                    'gap2= (914 * gap1) /1000 ' 74 default
                    'gap3= (519 * gap1) /1000 ' 42 default
                    'font=18
                    NroCol =  (ANCHO / anchofig ) + 4
                    '''cursorVert = 0 EL COMEDIT DEBE SEGUIR EL MISMO SE MODIFICA CON CTRL-P O ALT-M O TECLAS
                    '''cursorHori = 0
                    agregarNota=AGREGAR
                    menuMouse = 0
                    nota=0
                    DUR=0
                    nR=0
                    nROld=0
                    suenaunavez=0
                      
                    '''''' alloff( 1 ) no ahce falta aca para eso esta P
                    ' terminar version reducida de la secuencia
                    resumen=0 ' quita separacion de notas
                    copiar=0
                    vdur=0:vnota=0
                    ''terminar=NO_TERMINAR_BARRE_PANTALLA : Parar_De_Dibujar=NO
                    arrancarpantalla()
                    MOV_FLAG=0:CPlay=NO:Playb=NO:medio_metronomo_on=FALSE
                    MENSAJE_TEMPORARIO = ""
                    SeleccionarNuevaNota=FALSE
                    backspaceNotas=0 ''para borrar notas

               End If
               ' ----------------------INGRESO NOTAS-------------------------
               
               ' MAYUSCULAS PARA SOSTENIDOS
               ' Ahora en nota se guarda el semitono 1 a 12...,  DUR guarda la duracion
               If COMEDIT<>LECTURA Then ' ingreso de notas
                    
                    If MultiKey(SC_CONTROL) And MultiKey(SC_A)  Then ' A# Bb
                         nota= 2
                         If espacio > 0 Then
                              espacio=2
                         EndIf   ' hasta aca logica nueva
                         ' si estoy escribiendo espacio pero salto a otra nota, algo ilogico...
                         ' para eso dejamos ALT_GLRAF que resetee el espacio a 0 manualmente,
                         ' osi memuevo con flechas podrai enviar cero al espacio
                         '    if nota<> notaold THEN ' stnd by nola usare
                         '       espacio=0
                         '    EndIf
                         '========================================================================
                         ' AGREGARNOTA=1 IMPIDE LA ENTRADA DE NOTAS POR EL NUCLEO AUTOMATICAMENTE
                         '======================================================================
                         If COMEDIT=SOLO_MODIFICACION  Then
                              agregarNota = NO_AGREGAR
                         End If
                         Exit Do
                    End If
                    If MultiKey(SC_BACKSPACE) And COMEDIT=ENTRADA_NOTAS And backspaceNotas=0 Then ' BORRAMOS LA ULTIMA NOTA ENTRADA O FINAL DE SECUENCIA
                    Print #1,"backspace la puta que te pario debe ser 0   ";backspaceNotas
'''posnOff=posn + DurXTick(DURAUX) -1 = posn + nroPartesNotaOld -1,,, posn es la del on
'''posn=posnOff +1 -> posnoff=posn -1
'''MaxPos=posnoff +6  -> posnoff=MaxPos -6
'''pmTk(ntk).posn=posn
'''nroPartesNotaOld
''' posnon=MaxPos -6 -nroPartesNotaOld +1  = MaxPos -nroPartesNotaOld +5 
                       backspaceNotas=1
                        
                          Print #1,"nroPartesNotaOld ";nroPartesNotaOld
                          BorrarUltimaNotaEntrada()
                       Exit Do
                    EndIf   ''no funca por ahora
                    
                    If MultiKey(SC_CONTROL) And MultiKey(SC_C)   Then ' C#
                         nota = 11
                         If espacio > 0 Then
                              espacio=11
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         Exit Do
                    End If
                    
                    If MultiKey(SC_CONTROL) And MultiKey(SC_D)  Then ' D#
                         nota= 9
                         
                         If espacio > 0 Then
                              espacio=9
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         Exit Do
                    End If
                    
                    If MultiKey(SC_CONTROL) And MultiKey(SC_F) Then ' F#
                         nota= 6
                         
                         If espacio > 0 Then
                              espacio=6
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         Exit Do
                    End If
                    
                    If  MultiKey(SC_CONTROL) And MultiKey(SC_G)  Then ' G#
                         nota= 4
                         If espacio > 0 Then
                              espacio=4
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         Exit Do
                    End If
                    
                    If  MultiKey(SC_CONTROL) And MultiKey(SC_A)  Then ' A#
                         nota= 2
                         
                         If espacio > 0 Then
                              espacio=2
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         Exit Do
                    End If
                    If  MultiKey(SC_CONTROL) And MultiKey(SC_B)  Then ' B#  C
                         nota= 12
                         
                         If espacio > 0 Then
                              espacio=12
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         Exit Do
                    End If
                    
                    If  MultiKey(SC_CONTROL) And MultiKey(SC_E)  Then ' #E  F
                         nota= 7
                         
                         If espacio > 0 Then
                              espacio=7
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         Exit Do
                    End If
                    
                    
''''
/'                    
                    Select Case UCase(inKey) '' EN CTRL-N NO FUNCIONA EL INKEY!!
                    Case "C"
                         nota=12
                         If espacio > 0  Then
                              espacio=12
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         
                    Case "D"
                         nota=10
                         If espacio > 0  Then
                              espacio=10
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         
                    Case "E"
                         nota=8
                         If espacio > 0  Then
                              espacio=8
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         
                    Case "F"
                         nota=7
                         If espacio > 0  Then
                              espacio=7
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         
                    Case "G"
                         nota=5
                         If espacio > 0  Then
                              espacio=5
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         
                    Case "A"
                         nota=3
                         If espacio > 0  Then
                              espacio=3
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         
                    Case "B"
                         nota=1
                         If espacio > 0  Then
                              espacio=1
                         End If
                         If COMEDIT=SOLO_MODIFICACION Then
                              agregarNota = NO_AGREGAR
                         End If
                         ''puedo borrar pero al entrar de nuevo anda para la mierda
                         '   Case Chr(8) 'backspace
                         '   nota=0
                         '   pulsotab=0
                         '   Erase mel_undo, undo_acorde,undo_kant_intervalos
                         ''' Track(ntk).trk
                         '   Sleep 10
                         '   If  backspaceNotas=0 Then ' BORRAMOS LA ULTIMA NOTA ENTRADA O FINAL DE SECUENCIA
                         ''Print #1,"backspace la puta que te pario debe ser 0   ";backspaceNotas
                         '      backspaceNotas=1
                         ''      Print #1,"ENTRA A LA MIERDA "
                         '      BorrarUltimaNotaEntrada()
                         '      Exit Do
                         '   EndIf
                         
                    End Select

'/                    
''''
If MultiKey (SC_A) Then
 nota= 3
 If espacio > 0 Then
  espacio=3
 EndIf
 If COMEDIT=SOLO_MODIFICACION Then
  agregarNota = NO_AGREGAR
 EndIf
 Exit Do
EndIf

If MultiKey (SC_B) Then
 nota = 1
 If COMEDIT=SOLO_MODIFICACION Then
  agregarNota = NO_AGREGAR
 EndIf
 Exit Do
EndIf

If MultiKey (SC_C) Then
 nota = 12
 If espacio > 0  Then
  espacio=12
 EndIf
 If COMEDIT=SOLO_MODIFICACION Then
  agregarNota = NO_AGREGAR
 EndIf
 Exit Do
EndIf

If MultiKey (SC_D) Then
 nota= 10
 If espacio > 0 Then
  espacio=10
 EndIf
 If COMEDIT=SOLO_MODIFICACION Then
  agregarNota = NO_AGREGAR
 EndIf
 Exit Do 
EndIf

If MultiKey (SC_E) Then
 nota = 8
 If espacio > 0 Then
  espacio=8
 EndIf
 If COMEDIT=SOLO_MODIFICACION Then
  agregarNota = NO_AGREGAR
 EndIf
 Exit Do
EndIf

If MultiKey (SC_F) Then
 nota= 7
 If espacio >  0 Then
  espacio=7
 EndIf
 If COMEDIT=SOLO_MODIFICACION Then
  agregarNota = NO_AGREGAR
 EndIf
 Exit Do
EndIf

If MultiKey (SC_G) Then
 nota= 5
 If espacio >  0 Then
  espacio=5
 EndIf
 If COMEDIT=SOLO_MODIFICACION  Then
  agregarNota=NO_AGREGAR
 EndIf
 Exit Do
EndIf

                    
                    '----teclado
                    ' nueva escritura de teclado midi sobre roll, en esta nueva forma no es on line uno por uno,
                    ' mas bien cuando todos los on obtienen su correspondiente off se libera la informacion y
                    ' se procesa como un todo, pdoriamos hacerlo parcialmente t alvez a medida que cierran en off
                    '-----------------
                    
                    Dim  As UByte huboerror
                    Dim i1 As Integer
                    ' aca entra todaslas veces con cada ON Y OFF si estamos en grabarPenta=1
                    If GrabarPenta=1 Then
                         clickpista=0 ' para que no simule TAB
                         'Print #1,"DURK DURKOLD ";DURK, DURKOLD
                         '  If DURK=0  Then
                         '     EscribirMidiSobreRoll (notamidi(), durafig(), contid)
                         '    DURKOLD=DURK
                         '  EndIf
                         '  If DURK<>DURKOLD  Then
                         '    EscribirMidiSobreRoll (notamidi(), durafig(), contid)
                         '    DURKOLD=DURK
                         '  EndIf
                         
                         
                         ' duras () ahora seran 3 como antes pero * contid duraciones,, y silencios (no desarrollado)
                         ' seran durason y durasoff, flor de kilombito jjaja
                         ' OPCION NO MOSTRAR SILENCIOS,.,,,IF SILENCIO=0 ...
                         ' filtro1=128 :filtro2=144
                         ' ACA DEBER ENTRAR SOLO CUANDO 144=128 O SEA LA CANTIDAD DE ON=OFF, QUE CREO SE DARA
                         ' CUADNO huboerror=0 .los resultados deber ir en un vector
                         ' NOTA PARA UNA PRIMER PRUEBA PONEMOS VELMIDI=0 PARA TODOS LOS OFF
                         ' AUNQUE DATO3 NO SEA CERO , LALOGICA DE ROLLMUSIC NECESITA UN 0 PARA OFF
                         ' PORQUE NO SE SI LUEGO CONSTRUYE BIEN LAS LIGADURAS...(REVISAR ALGUN DIA)
                         If contid > 0  And (huboerror =0 Or huboerror=2 ) Then
                              ' Print #1, "entro a for contid ,huboerror ";contid,huboerror
                              For i1=1 To contid
                                   ' Print #1, "durafig(i1) ";durafig(i1)
                                   ' Print #1, "notamidi(i1).durk " ;notamidi(i1).durk
                                   numfloat=durafig(i1)/((60/tiempoPatron) / FactortiempoPatron)
                                   ' la duracion debe mantenerse constante por mas que el tempo cambie
                                   ' asi las figuras seran las mismas pero el tempo las tocara mas rapido nada mas
                                   ' si toco una negra a 120 no sera una corchea, sera una negra,,,
                                   '''If  numfloat  >= 0.01041666   Then
                                   
                                   notaMidiDurk=durafig(i1)
                                   
                                   If  numfloat  >= 0.005208325    Then
                                        'Print #1,"NUMFLOAT nota ";numfloat; " ";notamidi(i1).nota
                                        'If numfloat  > 0.02 And numfloat <= 7 Then
                                        For ii=1 To 44
                                             If numfloat > durcla(ii,1) And numfloat < durcla(ii+1,1) And ii< 45 Then
                                                  '   Print #1, "1) esta entre ",durcla(ii,1), " y ",durcla(ii+1,1), numfloat
                                                  numfloat=numfloat-durcla(ii,1)
                                                  numdurasmidi(i1)=1
                                                  Select Case notamidi(contid).dato1 ' 144 o 128
                                                  Case 144  'on
                                                       duras(contid,1).dura=ii
                                                       duras(contid,1).nota=notamidi(contid).nota
                                                       duras(contid,1).onoff = 1  ' on
                                                       duras(contid,1).velmidi=notamidi(contid).vel
                                                  Case 128 'off
                                                       duras(contid,1).dura=ii + 45 'silencios
                                                       duras(contid,1).nota=notamidi(contid).nota
                                                       duras(contid,1).onoff=2 'off
                                                       duras(contid,1).velmidi=0
                                                  End Select
                                                  
                                                  Exit For
                                             End If
                                             
                                        Next ii
                                        '                    Print #1,"---------teclado 1-------------------"
                                        For ii=1 To 44
                                             If numfloat > durcla(ii,1) And numfloat < durcla(ii+1,1) And ii< 45 Then
                                                  '          Print #1,"2) esta entre ",durcla(ii,1), " y ",durcla(ii+1,1),numfloat
                                                  numfloat=numfloat-durcla(ii,1)
                                                  numdurasmidi(i1)=2
                                                  Select Case notamidi(i1).dato1
                                                  Case 144  'on
                                                       duras(contid,2).dura=ii
                                                       duras(contid,2).nota=notamidi(contid).nota
                                                       duras(contid,2).onoff=1
                                                       duras(contid,2).velmidi=notamidi(contid).vel
                                                       duras(contid,1).dura=duras(contid,1).dura+90
                                                       
                                                       ' si tenemos una duracion 2, la anterior debe ser ligada => +90 se cambia
                                                  Case 128 ' off
                                                       duras(contid,2).dura=ii
                                                       duras(contid,2).nota=notamidi(contid).nota
                                                       duras(contid,2).onoff=2
                                                       duras(contid,2).velmidi=notamidi(contid).vel
                                                       duras(contid,1).dura=duras(contid,1).dura +90
                                                       
                                                  End Select
                                                  
                                                  Exit For
                                             End If
                                        Next ii
                                        '                              Print #1,"--------teclado 2 --------------------"
                                        For ii=1 To 44
                                             If numfloat > durcla(ii,1) And numfloat < durcla(ii+1,1) And ii< 45 Then
                                                  '          Print #1,"3) esta entre ",durcla(ii,1), " y ",durcla(ii+1,1),numfloat
                                                  numfloat=numfloat-durcla(ii,1)
                                                  numdurasmidi(i1)=3
                                                  Select Case notamidi(contid).dato1
                                                  Case 144
                                                       duras(contid,3).dura=ii
                                                       duras(contid,3).nota=notamidi(contid).nota
                                                       duras(contid,3).onoff=1
                                                       duras(contid,3).velmidi=notamidi(contid).vel
                                                       duras(contid,2).dura=duras(contid,2).dura+90
                                                  Case 128
                                                       duras(contid,3).dura=ii + 45
                                                       duras(contid,3).nota=notamidi(contid).nota
                                                       duras(contid,3).onoff=2
                                                       duras(contid,3).velmidi=0
                                                       duras(contid,2).dura=duras(contid,2).dura+90
                                                  End Select
                                                  
                                                  Exit For
                                             End If
                                        Next ii
                                        '     Print #1," NO HAY NUMDURASmidi 3 "
                                        numfloat=0
                                        
                                        
                                        
                                        Tiemposilencio=Timer
                                        
                                   End If
                              Next i1
                         Else
                              Tiempodelta = Tiemposilencio -Timer
                         End If
                         
                    End If
                    
                    
                    ' ------------fin teclado"
                    
                    If huboerror =2 Then
                         Print #1,"huboerro2 =2 contid > 24 notas! "
                    End If
                    
                    
               EndIf  ' COMEDIT<>LECTURA para ingreso de notas
               
               ' ----------------------FIN NOTAS-------------------------
               
               ' ----------INGRESO DE DURACIONES DE NOTAS -------------
               If COMEDIT<>LECTURA Then  'TERMINA EN 2929
                    ' PORQUE LA CONDICION PARAMETROS_ROLL? PARA ESTAR EN COMMEDIT TRUE ES CONDICION ESTAR
                    ' EN PARAMETROS_ROOL ES REDUNDATE CREO.....PUEDO ESTAR EL PARAMETROS_ROLL Y EN COMEDIT FALSE
                    If ( menuNew=PARAMETROS_ROLL Or menuNro=PARAMETROS_ROLL) Then
                         If MultiKey(SC_1) Then '' REDONDA
                              DUR = 1 :Exit Do   
                         End If
                         If MultiKey(SC_2) Then  '' BLANCA
                              DUR = 2:Exit Do
                         End If
                         If MultiKey(SC_3) Then  '' NEGRA
                              DUR = 3:Exit Do
                         End If
                         If MultiKey(SC_4) Then  '' CORCHEA
                              DUR = 4:Exit Do
                         End If
                         If MultiKey(SC_5) Then
                              DUR = 5
                              Exit Do
                         End If
                         If MultiKey(SC_6) Then
                              DUR = 6:Exit Do
                         End If
                         If MultiKey(SC_7) Then
                              DUR = 7:Exit Do
                         End If
                         If MultiKey(SC_8) Then
                              DUR = 8:Exit Do
                         End If
                         
                         '---*****************TECLAS MODIFICACION ********************************************-------------------------------------
                         ' CURSOR MODIFICCION DE NOTAS ergo usamos nota=0 para evitar entrada normal
                         ' REVISAR REVISAR REVISAR JMG JMG JMG WWWWWWWWWWWWWWWWWWW
                         If MultiKey(SC_CONTROL) And MultiKey(SC_9) Then 'espacio en edit sin cursor
                              ''DUR = 190 ELIMINAMOS EL 190
                              nota=0:Exit Do
                         End If
                         
                         If MultiKey(SC_9) Then 'espacio en edit sin cursor
                              DUR = 181
                              nota=0:Exit Do
                         End If
                         If MultiKey(SC_CONTROL) And MultiKey(SC_0) Then ' BORRA NOTAS ON OFF, CON X
                              borrar=1  ''BORRA NOTA COMPLETA SIN X EN CTRL-M, EN CTRL-N BORRA NOTA SIN NOMBRE
                              nota=0
                              Exit Do
                         End If
                         If MultiKey(SC_CONTROL) And MultiKey(SC_END) Then ' fin seq en edit sin cursor
                              DUR=182
                              '     print #1,"DUR=182 !"
                              NOBUSCAR=SI '' NO BUSCAR LUGAR NOTA PROXIMA    
                              nota=0
                              Exit Do
                         End If
                         If MultiKey(SC_ALT) And MultiKey(SC_END) Then ' fin DE NOTA
                              DUR=183 ' PONE UN FIN DE NOTA '>'
                              nota=0
                              NOBUSCAR=SI '' NO BUSCAR LUGAR NOTA PROXIMA
                              Exit Do
                         End If
                         
                         If MultiKey(SC_ALT) And MultiKey(SC_0) Then ''BORRA AISLADOS CON EXCEPCION
                              borrar=2 ' EN CTRL-M BORRA NOTA COMPLETA SI ME POSO EN ON, EN OFF LO BORRA SIN BORAR EL ON
                              nota=0   ' EN CTRL-N BORRA ON SOLO Y OFF SOLO , SIEMPRE SOLO UNACOSA
                              Exit Do
                         End If
                         If MultiKey(SC_0) Then ' BORRA NOTA COMPLETA CON X EN CTRL-M
                              nota=0  ' EN CTRL-N BORRA CON NOMBRE DE NOTA
                              DUR = 0:Exit Do
                         End If
                         
                         
                         If MultiKey(SC_PERIOD) Then
                              pun = 1  ' puntillo
                         End If
                         ''  If MultiKey(SC_MULTIPLY) Then ' KEYPAD *
                         ''     cuart=1
                         ''   Exit Do
                         ''  EndIf
                         
                         If MultiKey(SC_S) Then
                              silen = 1
                              Exit Do  ' silencio
                              ' indicadorde silencio solo para calculo de compas
                         End If
                         If MultiKey(SC_t) Then
                              tres = 1
                              Exit Do  ' tresillo
                              ' indicadorde tresillo solo para calculo de compas
                         End If
                         
                         If MultiKey(SC_CONTROL) And MultiKey(SC_DELETE) Then
                              ' BORRAR COLUMNA AUTOMATICO LUEGO DE BORRAR NOTAS CON 0 Y X
                              ' no anda bien 12-12-2021 se cambia a marcar por zona columna o columnas
                              ' lo marcad ocon espacio y x se marca con 190,190
                              borrarColumnasMarcadas() 'podria reemplazarse por borrarZona
                         End If
                         
                    End If
                    ' este delete esta fuera porque podra ser usado con cualquier comedit
                    ' y en la ventana de control o sea la del menu inicial  no el grafico.
                    If  borrar=0 And MultiKey(SC_DELETE)  Then ''cambia a silencio o nada le suma 16+16 ver eso!!!!!!!
                         borrar=1
                    End If
                    ' EL SALTO POR OMISION SERA EL  QUE ELIJA EL USUARIO CON LA DURACION DE 1 A 8 O 0
                    ' PARA VOLVER A 1
                    'preparamos las teclas para saltar desde un onoff=2 al proximo
                    
                    
                    ' ojo ver q no haYa  exit do antes !!!!! ?????
               EndIf ' COMMEDIT TRUE CTRL-M
               
               
               ' ----HELP PRUEBA DE TEXT
               If MultiKey(SC_CONTROL) And MultiKey(SC_F1) Then
                    Shell ("start notepad " + ROLLDIR + "recur\TECLAS_RAPIDAS.txt")
                    Exit Do
               End If
               
               If MultiKey(SC_F1) Then
                    ' por ahora solo traeremos un texto, luego usaremos llamar
                    ' a un archivo de help chm..
                    Shell ("start notepad " + ROLLDIR + "ayuda.txt")
                    Exit Do
                    ' estopodemos hacer ayuda contextual
                    '' Define character range
                    '.DRAWASTRING CON FONT DEUSUARIO A VECES SEGUN COMO SE COMPILE HACE CERRAR LA APLICACION
                    ' ELIMINADO NOUSAR ESE METODO, USAREMOS CAIRO...(para todo veo ....)
               End If
               '

               If MultiKey(SC_ALT) And MultiKey(SC_R)  Then ' eliminar barrar ritmo 0
                    For i9 As Integer=1 To pmTk(ntk).maxpos
                        compas(i9).Posi=0
                        compas(i9).nro = 0
                    Next i9 
                    Exit Do
               End If

               If MultiKey(SC_R)  Then ' recalculo de barras compas a veces no anda ¿?
                    RecalCompas(ritmo) ' jmg 01-04-21
                    Exit Do
               End If
               
               
               If COMEDIT=LECTURA Then ' construir cifras para copiar Nveces por ejemplo
                    ' ESTO NO VA EN COMEDIT INGRESO_NOTAS!!!
                    
                    If MultiKey(SC_1) Then
                         cifra = "1"
                         DUR=1
                         Exit Do
                    End If
                    If MultiKey(SC_2) Then
                         cifra = "2"
                         DUR=2
                         Exit Do
                    End If
                    If MultiKey(SC_3) Then
                         cifra = "3"
                         DUR=3
                         Exit Do
                    End If
                    If MultiKey(SC_4) Then
                         cifra = "4"
                         DUR=4
                         Exit Do
                    End If
                    If MultiKey(SC_5) Then
                         cifra = "5"
                         DUR=5
                         Exit Do
                    End If
                    If MultiKey(SC_6) Then
                         cifra = "6"
                         DUR=6
                         Exit Do
                    End If
                    If MultiKey(SC_7) Then
                         cifra = "7"
                         DUR=7
                         Exit Do
                    End If
                    If MultiKey(SC_8) Then
                         cifra = "8"
                         DUR=8
                         Exit Do
                    End If
                    If MultiKey(SC_9) Then
                         cifra = "9"
                         DUR = 9
                         Exit Do
                    End If
                    If MultiKey(SC_0) Then
                         cifra = "0"
                         DUR=0
                         Exit Do
                    End If
                    ' v23 agregado  inicio
                    If MultiKey(SC_PERIOD) Then
                         pun = 1  ' puntillo
                    End If
                    ''  If MultiKey(SC_MULTIPLY) Then ' KEYPAD *
                    ''     cuart=1
                    ''   Exit Do
                    ''  EndIf
                    
                    If MultiKey(SC_S) Then
                         silen = 1
                         Exit Do  ' silencio
                         ' indicadorde silencio solo para calculo de compas
                    End If
                    If MultiKey(SC_t) Then
                         tres = 1
                         Exit Do  ' tresillo
                         ' indicadorde tresillo solo para calculo de compas
                    End If
                    ' v23 agregado fin
                    
                    If pasoZona1 > 0 And pasoZona2 > 0 And copiarZona=0 And cifra<>""  Then
                         digito= digito + cifra
                         numero = cint(digito)
                         '    print #1,"numero ", numero
                         copi=numero
                         cifra=""
                         Exit Do
                    End If
                    
                    If MultiKey(SC_CONTROL) And MultiKey(SC_HOME) Then
                         'TODA LA SECUENCIA ENTRA EN UN PANTALLA
                         '  anchofig = MaxPos/ANCHO
                         anchofig =ANCHO/MaxPos
                         NroCol =  (MaxPos / anchofig ) + 4
                         ANCHO3div4 = ANCHO * 3/4
                         gap1= anchofig*6  ''' porque tanto??
                         gap2= (914 * gap1) /1000 ' 74 default
                         gap3= (519 * gap1) /1000 ' 42 default
                         
                         Exit Do
                         
                    End If
                    
                    If MultiKey(SC_HOME) Then
                         posicion=1
                         posishow=posicion
                         Exit Do
                    End If
                    
                    If MultiKey(SC_J) And resumen=0 Then
                         resumen=1
                         Exit Do
                    End If
                    If MultiKey(SC_L) And resumen=1 Then
                         resumen=0
                         Exit Do
                    End If
                    
                    
                    If MultiKey(SC_END)  Then
                         posicion=MaxPos - NroCol*3/4
                         
                         posishow=posicion
                         Exit Do
                    End If
                    
                    ' ESTE LLAMADO ACTUA EN COMEDIT=FALSE Y CON pasoZona 1 y/o 2
                    If MultiKey(SC_CONTROL) And MultiKey(SC_DELETE) Then
                         ' BORRAR COLUMNA UTOMATICO LUEGO DE BORRAR NOTAS CON ctrl-9 Y X
                         ' no anda bien 12-12-2021 se cambia a marcar por zona columna o columnas
                         borrar=0 '' PARA QUE NO EJECUTE EL OTRO COMANDO   
                         borrarColumnasMarcadas()
                         Exit Do
                    End If
                    
                    If MultiKey(SC_ALT) And MultiKey(SC_DELETE) Then ''cambia a silencio o nada le suma 16+16 ver eso!!!!!!!
                         ' borra zona per odeja espacio en blanco 14-05-2026
                         borrar=0 ' PARA QUE NO EJECUTE EL OTRO COMANDO BORRAR=0 AND DELETE
                         If pasozona1 > 0 And pasozona2 > 0 Then
                              
                              borrarZona("TODO")
                              Exit Do
                         End If
                    End If
                    
                    If multikey(SC_DELETE) Then ''cambia a silencio o nada le suma 16+16 ver eso!!!!!!!
                         ' borra zona per odeja espacio en blanco
                         borrar=0 ' PARA QUE NO EJECUTE EL OTRO COMANDO BORRAR=0 AND DELETE
                         If pasozona1 > 0 And pasozona2 > 0 Then
                              borrarZona("")
                              Exit Do
                         End If
                    End If
                    If ACENTO =  SI And MultiKey(SC_F)  And pasoZona1 > 0 Then
                        'INSERTAR EN LA COLUMNA ACENTO FUERTE  VF
' LUEGO DE CARGAR EL ACENTO EN EL GRAFICO Y EN LA SECUENCIA 
' RESETEAR A ACENTO=SI                      
                       ACENTO=-1  
                    EndIf
                    If ACENTO =  SI And MultiKey(SC_S) And pasoZona1 > 0 Then
                        'INSERTAR EN LA COLUMNA ACENTO SEMI FUERTE VS
                       ACENTO=-3   
                    EndIf
                    If ACENTO =  SI And MultiKey(SC_D)  And pasoZona1 > 0 Then
                        'INSERTAR EN LA COLUMNA ACENTO DEBIL   VD
                       ACENTO=-2
                    EndIf

               EndIf ''' fin comedit=lectura y cifras
               
               ''sacado fuera para que se pueda usar en edicion ctrlm y n escuchar las notas
               '' lo mismo haremos con el playAll - ok funciona siempre ..24-12-2025
               '' LO QUE SIGUE ESTA FUERA DE COMEDIT ES PARA TODO COMEDIT VEREMOS SI CONVIENE
               If MultiKey(SC_LSHIFT) And MouseButtons And 1 And trasponer=0  And suenaunavez=0 Then
                    Print #1,"SC_LSHIFT) And MouseButtons And 1 And trasponer=0 "
                    Dim As Integer lcurpos,lnotacur
                    lcurpos=(mousex -gap1)/anchofig
                    If lcurpos <=0 Then 
                       lcurpos=1
                    EndIf 
                    lnotacur=nsE
                    indicePos=lcurpos + posishow
                    nR=PianoNota + SumarnR(PianoNota)
                    resultado= BuscarNota (1,lcurpos, lnotacur,1) ' para trasponer  busca todo on off etc
                    indicePos=lcurpos + posishow
                    RollDur=CInt(Roll.trk(indicePos,nR ).dur)
                    Print #1,"RESULTADO  BuscarNota (1,lcurpos, lnotacur) ", resultado
                    'PRIMERO SIEMPRE MARCAMOS LA NOTA ONOFF=2 Y SI QUEREMOS MARCAR UN FIN DE NOTA AL FINAL
                    ' DE LA ZONA HACERLO DESPUES DE MARCAR EL ONOFF=2
                    
                    If resultado=0 Then
                         
                         Dim k1 As Integer
                         k1=CInt(pmTk(0).portout)
                         portout=k1
                         portsal=CUByte(portout)
                         resultado=CheckPortout(k1)
                         ''kokoko
                         If resultado =0 Then
                              ChangeProgram ( pmTk(0).patch, pmTk(0).canalsalida, k1)
                              Eco   (1,  pmTk(0).canalsalida,k1)
                              Chorus(1,  pmTk(0).canalsalida,k1)
                              suenaunavez=1
                              noteon(cubyte(PianoNota),80,pmTk(0).canalsalida,k1,1,1)
                              If RollDur=185 Then
                                   RollDur=3
                              End If
                              duracion(Timer, relDur(RollDur) )
                              Print #1,"RollDur ",RollDur
                              noteoff(cubyte(PianoNota),40,pmTk(0).canalsalida,k1,1,1)
                         End If
                    End If
               End If
               ''FORMA DE MANEJAR COMANDOS CON ALT + COMANDO ENTRADO EN LINEA DE COMANDOS
               '' esta forma diferida permite cambiar a roll grafico y posicionar el mouse por ejemplo
               '' en una octava deseada para la version 2 de gen y recien ahi disparar el comando
               '' con una sola tecla ALT.
 '              If MultiKey (SC_ALT) And comando  >"" Then
 '                   Select Case UCase(comando) ' muchos comandos posibles...
 '                   Case "GEN"
 '                        CTRL1063 ()
 '                        comando=""
 '                   End Select
 '              End If
               ' If MultiKey (SC_CONTROL) And MultiKey(SC_V) And trazovolumen=0 Then
               '' no funciona como se espera, por ahora se suspende modificar volumen en forma grafica
               ''     trazovolumen=1
               ''  '  VERVOLUMEN (Roll)
               '''    VolumenGrafico  (c, Roll)
               ' EndIf
               ' --------------------------[NUCLEO]---------------------------
'' LOS INICIOS DE NOTAS A VECES COMEN EL FINAL DE LA NOTA ANTERIOR SI ESTAN EN LA MISMA ALTURA, NO SE PUEDE
'' REPRODUCIR EL ERROR YA LO INTENTE Y DA TODO PERFECTO,,,,SOLO SERIA CUESTION DE VER SI EN LA POSICION
'' QUE VA A ESCRIBIR HAY UN OFF1 Y SI ES ASI SUMARLE 1 EN 1B - codigo en 12-11-2026
               
               ' <<<<<<<<<<<<  detector notas >>>>>>>>>>>>>>>>>>>>
               ' O P I L F E W (redonda, blanca,negra, corchea, semicorchea, Fusa, Semifusa).
               ' ser con las letras CDEFGAB, con sostenido las mismas pero con CTRL
               ' las duraciones seran los numeros 1,2,3,4,5,6,7 correpondientes
               ' a O P I L F E W, cuyas relaciones aon 1,2,4,8,16,32,64
               ' la sduraciones con puntillo se le agrega allado derecho un +, ej I+=negr conpuntillo
               ' el signo + tamien significara ligdura o sea I+L = negra ligda a corchea = I+
               ' untresillo simplemente se coloca un 3 junto a la figura 3III = tresillo de negra.
               ' ------------DETECCION DE OCTAVA-----NUCLEO CARGA ENTRADA---
               ''
               ' si no uso 1 + inicioDeLEctura y  uso posicion que pasa?
               ' el programa no sabe donde el usuario colocara una nota nueva en la pantalla
               ' pero si sabe en que posicion arranca la vista ergo ya no haria falta posn
               ' que revise desde el principio SINO DESDE posicion ficticimente hacia eso
               ' al usar iniciodeLectura, pero eso sí, con inicio congelaba el movimiento
               ' del roll ante una entrada de nota hasta el próximo incremento de pantalla
               ' SOLO SEUSAPARAINGRESO DE NOTAS NUEVAS ..VERIFICANDO JMG
               'Print #1,"llega a Nucleo numdurasmidi, nota,nRk  ",numdurasmidi,RelnRnE(nRk), nRk
               If numdurasmidi(1)=0 Then numdurasmidi(1)=1 End If
               
               ' fuerza escritura en roll de las notas entradas por midi sobre el nucleo de teclas de roll.
               Dim As UByte ij=1,ija=1
               Dim As Integer posnarranca
               Dim As Integer verticalEnOctavaVacia
               If GrabarPenta=0 Then
                    contid=1
                    numdurasmidi(1)=0
               End If
               
               '''For ija =1 To contid
               
               For ij= 1 To numdurasmidi(ija)
                    'Print #1,"GrabarPenta duras(ija,ij) "; GrabarPenta; " "; duras(ija,ij).dura
                    ''Print #1,"numdurasmidi(ija), ija, ij "; numdurasmidi(ija), ija, ij
                    If GrabarPenta=1 And duras(ija,ij).dura > 0 And HabilitarMIDIIN > 0  Then
                         DUR=DUR+duras(ija,ij).dura
                         ' nRk es dato2 la notapian oreal que entra por midi
                         '  Print #1,"NUCLEO DUR ",DUR
                         ' la siguiente nota es semitono para rollmusic, sale de notapiano midi
                         If ij=1 Then
                              nota=relnRnE (duras(ija,ij).nota) ' de 0 132 a 1 a 12 notapiano a semitono
                              'Print #1,"NUCLEO nota ",nota '' esto esta mal revisar
                              estoyEnOctava = (duras(ija,ij).nota +nota +1)/13 ' la 1er nota es notapiano
                         End If
                         'controlEdit=0
                         ''octavaEdicion=estoyEnOctava
                    End If
               Next ij
               ij= numdurasmidi(ija)
               If Tiempodelta > 0 And GrabarPenta = 1 Then
                    DUR=TiempoDelta
               End If
               
                    
                    If COMEDIT=ENTRADA_NOTAS  And nota > 0 And agregarNota=AGREGAR  And carga=0 And nota <=182   Then ' 182 entra el fin de archivo
                         curposClickDErecho=0 'vamos a cambiar una nota y si es por cambiadur=1 y CTRL-N se debe resetear
                         ' agregue cambiadur para que entre las modificaciones de cursor en ticks
                         Print #1,"------NUCLEO ENTRANDO NOTA-----------------------------------------------------DUR---", DUR
                         ' Print #1,">>>START NUCLEO-COMPAS VECTOR posn: "; posn; "suma:";acumulado
                         ' Print #1,">>>START NUCLEO-COMPAS PROCESANDU DUR: " ; DUR;_
                         '    " nota: ";nota; " figura: ";figura(DUR)
                         ' Print #1,"entro nota ",  nota;"=";  NotasGuia (nota-1) 'nota 1 a 12 o 0 11 inversa?
                         ' ACA PODRIA SER EL PROBLEMA PPPPPPPPP
                         NuevaCancion=SI ''15-05-2026 los efectos no van debo sacarlo
                         If nota >=1 And nota <=12  And DUR=0 And menuOldStr <> "[GEN]" Then 'falla no se acepta la entrada 28 feb 25
                              nota=0
                              Exit Do
                         End If
                         '22-02-2026 GEN
                         If menuOldStr ="[GEN]" Then ' GENERA UNA SECUENCIA ALEATORIA
                              menuOldStr =""
                              COMEDIT=LECTURA
                         End If
                         '' Print #1,"NUCLEO empieza posn, posnOff ";posn; " ";posnOff
                         If posn=0 Then ''+posnOff ''InicioDeLectura
                              posn=2
                         Else ' esto no estaba en 383
                              ''  If pmTk(ntk).posn > 0 Then
                              ''     posn=pmTk(ntk).posn
                              ''  EndIf
                         End If
                         '' Print #1,"posn "; posn
                         
                         If controlEdit=0  Then
                              controlEdit=1
                              octavaEdicion=estoyEnOctava
                         End If
                         '   print #1,"estoyEnOctava ";estoyEnOctava
                         ' And octavaEdicion = estoyEnOctava
                         If estoyEnOctava <> 99  And octavaEdicion = estoyEnOctava Or (GrabarPenta=1 And DUR >0 )Then ' estoy en una octava
                              '  If indice <= 0 Then
                              '      indice = 1
                              '  EndIf
                              '  If indice >= 128 Then
                              '      indice = 128
                              '  EndIf
                              If pasoZona1 > 0 Then ''15-05-2026
                                   ''     Print #1,"posn que venia "; posn
                                   posn=pasoZona1
                                   NuevaCancion=SI ''SACAMOS EFECTOS QUE CANCELA
                                   ''    Print #1,"posn que va por pasozona1 "; posn
                              End If
                              
                              ''' no seria mejor estoyEnOctava < 90 ???? ver 30-08-2026 kokito
                              If nota > 0 And estoyEnOctava < 90 And estoyEnOctava >=1  Or (GrabarPenta=1 And DUR >0 ) Then
                                   
                                   ' ====>  Control PAgindo Horizontal <=======
                                   '      kNroCol= Int(posicion/60)
                                   '       print #1, "A:Roll.trk((nota +(estoyEnOctava -1) * 13),posn).nota ", _
                                   '       Roll.trk((nota +(estoyEnOctava -1) * 13),posn).nota
                                   ' PARA USAR ESTO CON ENTRADA POR MOUSE SOLO DEBO DETERMINAR EL SEMITONO...
                                   ' y hacer nota=semiotono 1 a 11 con el mouse...el esto es automtico...
                                   Do ' nota es semitono ahora va de 0 a 11 debo restar 1 a nota
                                        ' Print #1,"posn, nota, estoyEnOctava ",posn,nota,estoyEnOctava
                                        '    Print #1,"Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).nota ",Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).nota
                                        '    Print #1,"Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur ",Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur
                                        ' deberia agregar aca nota=181???
                                        '' Print #1,"NUCLEO posn,(12-nota +(estoyEnOctava -1) * 13) ", posn,(12-nota +(estoyEnOctava -1) * 13)
                                        
                                        If estoyEnOctava=90 Then ' entre dos octavas en 654 de RollLoop GrabarPenta=0 se ajusta a 90
                                             Exit Do,Do
                                        Else
                                             If pasoZona1=0 Then ' 15-05-2026
                                                  If Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).nota = 0 Or Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = 182   Then
                                                       posicion=posn
                                                       '182 el fin de archivo lo puedo pisar para seguir la secuencia O EL 183 fin del evento ojo!!!
                                                       ''           print #1, "ingreso a NUCLEO POSICION=POSN va al final siempre ", posicion
                                                       Exit Do
                                                  End If
                                             Else
                                                  If pasoZona1 > 0 Then ' 15-05-2026
                                                       posicion=posn
                                                       '182 el fin de archivo lo puedo pisar para seguir la secuencia O EL 183 fin del evento ojo!!!
                                                       ''            print #1, "ingreso a NUCLEO POSICION=POSN por PASOZON1 del usuraio no va al final ", posicion
                                                       Exit Do
                                                  End If
                                                  
                                             End If
                                        End If
                                        If HabilitarMIDIIN =0 And  GrabarPenta=0  Then
                                             posn = posn + 1
                                             Print #1,"1) LOOP DO posn = posn + 1 ";posn
                                             Exit Do '''''22-11-2026 SE BORRO EL EXIT DO NO SE  COMO       
                                             '  pmTk(ntk).posn =posn ' 383 un posn para cada pista 08-05-2026
                                             '  pmTk(ntk).MaxPos =posn +6' 15-05-2026
                                             '  MaxPos =posn +6' 15-05-2026
                                        End If
                                        
                                        If HabilitarMIDIIN > 0  And GrabarPenta=1  Then
                                             If DUR <= 0.03  Then ''' DECIMAL??? ESTA MAL ES RELdur ... REVISAR KOKITO
                                                  'seria un acorde se esciben en la misma posicion
                                             Else
                                                  posn = posn + 1
                                                  ''Exit Do '''''DEBE TENER  IGUAL???? 22-11-2026  
                                                  '' pmTk(ntk).posn =posn ' un posn para cada pista 08-05-2026 383
                                                  '' pmTk(ntk).MaxPos =posn +6' 15-05-2026
                                                  '' MaxPos =posn +6' 15-05-2026
                                                  
                                             End If
                                        End If
                                        
                                        
                                        '---control barrido de pantalla columna
                                        If (posn > NroCol + InicioDeLectura) Then
                                             InicioDeLectura=InicioDeLectura + NroCol
                                             ''    Print #1,"NUCLEO::CONTROL DE PANTALLEO  NroCol,InicioDeLEctura ", NroCol,InicioDeLEctura
                                        End If
                                        ''    print #1, "ingreso a NUCLEO posn ",posn
                                        '--------------
                                   Loop
                                   ''Print #1,"SALIO DEL LOOP DE UBICACION DE POSN "
                                   '' fileflush(-1)
                                   ''' se ajsuta despues MaxPos=Posn +1
                                   '   Print #1,"posn, Maxpos,nota ",posn,Maxpos,nota
                                   '  pmTk(ntk).posn=posn
                                   '  pmTk(ntk).MaxPos=MaxPos
                                   
                                   
                                   '--- AUMENTO DE CAPACIDAD DEL VECTOR  4 min activar banderas
                                   If CantTicks - MaxPos < PPQN * 16  Then ''4 compases en 4/4
                                      ''terminar=NO_TERMINAR_CON_DATOS_CARGADOS
                                      ''Parar_De_Dibujar=SI
                                      detenerpantalla()
                                        Print #1,"hace backup....." ' si no hay nombre usa fecha"
                                        If intentos=0 Then
                                             LLAMA_GRABAR_ROLL("",intentos)
                                        End If
                                        ''GrabarRoll() ''hacer un backup !!!
                                        ''' Sleep 1000,1 es un mismo hilo no ahce falta
                                        intentos=0
                                        CantTicks=CantTicks + PPQN * 240 ' incremento el tamaño en 4  min
                                        ReDim Preserve (Roll.trk ) (1 To CantTicks,NB To NA)
                                        ReDim Preserve compas(1 To CantTicks)
                                        ReDim Preserve (RollAux.trk) (1 To CantTicks, NB To NA)
                                        ' ¿a que ntk apunta al 0 o al de cancion ?
                                        Print #1,"REDIM EN NUCLEO DE TRACK NTK= ", ntk
                                        ReDim Preserve (Track(ntk).trk)(1 To CantTicks,1 To lim3)
                                      ''terminar=NO_TERMINAR_BARRE_PANTALLA
                                      ''Parar_De_Dibujar=NO
                                      arrancarpantalla()
                                   End If
                                   
                                   '' ESTO ME UBICA EN QUE RENGLON DE LA OCTaVA ESTOY SN USAR EL MOUSE
                                   ' CON EL MOUSE tambien se hizo
                                   ' >>>>>>CARGA ROLL NOTA Y EL ON :---------------------------------
      '' 12-11-2026 SI HAY UN OFF1 FINAL DE NOTA ANTERIOR EN LA MISMA ALTURA SUMAR 1 TICK
                                   If Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).onoff = 1 Then
                                      posn=posn+1 '' se desea evitar pisar finales de nota > no ligadas 
                                   EndIf
Print #1, "posicion del on siguiente posn, nota, posnoff "; posn, nota, posnoff
                                   Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).nota = nota 'carga visualizacion
                                   Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).onoff = 2 'on de la nota
                                   
                                   ' para indicar  que la columna almacena datos de una nota, ej 4 a 8
                                   ' 12 + (8-2)*13 + 8 - 4= 90 +8 -4 = 94
                                   
                                   If  GrabarPenta=1 And  HabilitarMIDIIN > 0  Then
                                        ''Print #1,"IJA IJ duras(ija,1).velmidi "; ija, ij,duras(ija,1).velmidi
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).vol = _
                                        duras(ija,1).velmidi ' tomamos la 1 e lloop ya termino aca no tiene sentido
                                        ' estoy fuera del loop ija => ij sera 4 se paso...pero el vol con el  1 es suficiente
                                   End If
                                   
                                   ''Print #1,"NUCLEO: Posn,nota,EstoyEnOctava ",posn,nota,EstoyEnOctava
                                   nR=(12-nota) + (estoyEnOctava -1 ) * 13
                                   PianoNota= nR - restar (nR)
                                   '' print #1,"' cargo TRACK nro, PianoNota ",ntk,PianoNota
                                   Track(ntk).trk(posn,1).nota= PianoNota '
                                   Track(ntk).trk(posn,1).onoff = 2
                                   ''' despuesd de la duracion Roll.trk(posn+1,(12-nota +(estoyEnOctava -1) * 13)).dur = 182
                                   
                                   'cargo TRACK
                                   ' despues de la duracion Track(ntk).trk(posn+1,1).dur= 182
                                   '''Print #1,"posnOff+6,(12-notaOld  +(estoyEnOctavaOld  ",posnOff,notaOld,estoyEnOctavaOld
                                   
                                   '''Sleep 50 11-06-2026
                                   ' cargamos Roll entonces Duracion no lo mostrara como "./."
                                   ' solo conrolara la posicion, quedndo solo ese simbolo paralaa entrada
                                   ' especifica del usuario....
                                   ' llena todo de espcio por eso  aparece la duracion
                                   ' cargada al siruarme en lugaressin nota o sea crgr nota
                                   ' nuevdonde no habia paso siguinte crgral not hbilitarencursos
                                   ' la crg de roll
                                   'print #1,"-------------------------------------------"
                                   'print #1," estoyEnOctavaOld=estoyEnOctava OLD:";estoyEnOctavaOld
                                   'print #1," estoyEnOctavaOld=estoyEnOctava NEW:";estoyEnOctava
                                   'print #1," NOTAOLD ";notaold
                                   'print #1," NOTA    ";nota
                                   'print #1," dur "; DUR
                                   'print #1," pesoDur "; pesoDur(DUR)
                                   'print #1," figura "; figura(DUR)
                                   'print #1,"-------------------------------------------"
                                   
                                   Dim As Integer noct,i ''oclog = 8 - (estoyEnOctava-1)
                                   ' barre solo vertical no la posicion
                                   For noct = desde To hasta
                                        For i= 0 To 11 ' gracias a esto anda acordes¿?
                                             If i= 12 - nota  And noct = estoyEnOctava  Then
                                                  Continue For
                                             Else
                                                  ' semitono ahroa va de 0 a 11 para Roll -> i-1 21-07-2021 jmg
                                                  ' si estoy en fin de sec 182-> nota=0 dur=182
                                                  If Roll.trk(posn,(i +(noct -1) * 13)).nota = 0 And Roll.trk(posn,(i +(noct -1) * 13)).nota < 182  Then ' no borra 182
                                                       ''  print #1,"^^^^ cambia 0 en i";i; "octava "; noct
                                                       If pasoZona1=0 Then ' 15-05-2026
                                                            Roll.trk(posn,(i +(noct -1) * 13)).nota = 181
                                                            Roll.trk(posn,(i +(noct -1) * 13)).dur  =  0 
                                                            Roll.trk(posn,(i +(noct -1) * 13)).onoff  = 0
                                                       End If
                                                  End If
                                                  ' If Roll.trk((i +(noct -1) * 13),posn).nota = 182 And posn<>MaxPos Then
                                                  ' print #1,"^^^^ cambia 182 en i";i ; "octava "; noct
                                                  '    Roll.trk((i +(noct -1) * 13),posn).nota = 181
                                                  ' EndIf
                                             End If
                                        Next i
                                   Next noct
                                   
                                   ' para track permitir acordes no tiene sentido!! ME PA QUE SI
                                   For i=1 To lim2
                                        If Track(ntk).trk(posn,i).nota = 0 And Track(ntk).trk(posn,i).dur <182    Then
                                             ''  print #1,"^^^^ cambia 0 en i";i; "octava "; noct
                                             If pasoZona1=0 Then ' 15-05-2026
                                                  Track(ntk).trk(posn,i).nota = 181
                                                  Track(ntk).trk(posn,i).dur  = 0
                                             End If
                                        End If
                                   Next i
                                   
                                   notaOld=nota
                                   pmTk(ntk).notaold=CUByte(notaold)
                                   ''  Print #1,"carga notaold";notaold
                                   estoyEnOctavaOld=estoyEnOctava
                                   
                                   ''Print #1,"DUR Q ENTRA  ANTES DE ANALIZAR LO QUE SIGUE + PUN ETC ";DUR
                                   ' los bloques de durcion se repiten de a 3, el incr es por bloque
                                   ' si voy al 2do bloque de 3 el incrdeja de ser 0 y pasa a 27 respectro de la
                                   ' 1er linea l cargo TRAck como 2da linea
                                   If cuart=0 And pun = 0 And doblepun=0 And tres=0 And silen=0 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR 'era duracion
                                        Track(ntk).trk(posn,1).dur = DUR
                                        'DUR nunca se ahce cero solo para espacio ergo si pulso
                                        ' la misma u otra nota sigue con la misma duracion
                                        incr=0
                                   End If
                                   ' CUART
                                   If cuart=1 And pun = 0 And doblepun=0 And tres=0 And silen=0 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 9 'era duracion
                                        Track(ntk).trk(posn,1).dur = DUR +9
                                        'DUR nunca se ahce cero solo para espacio ergo si pulso
                                        ' la misma u otra nota sigue con la misma duracion
                                        incr=0
                                   End If
                                   ' PUNTILLO
                                   ' 3I* = I = 1 , el puntillo a un 3 suma dando la figura de la q proviene.
                                   If cuart=0 And pun = 1 And doblepun=0 And tres=0 And silen=0 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 18 'era dur
                                        Track(ntk).trk(posn,1).dur = DUR + 18
                                        incr=0
                                   End If
                                   'DOBLE PUNTILLO
                                   If cuart=0 And pun = 0 And doblepun=1 And tres=0 And silen=0 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 27
                                        Track(ntk).trk(posn,1).dur = DUR + 27
                                        incr=0
                                   End If
                                   ' SEGUIR  JMG
                                   If cuart=0 And pun = 0 And doblepun=0 And tres=1 And silen=0 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 36
                                        Track(ntk).trk(posn,1).dur = DUR + 36
                                        incr=0
                                   End If
'''el comienzo de la siguiente nota lo da el final de la nota anterior +1 o 2
                                   ' -----fin 1er bloque ------------------------
                                   
                                   If cuart=0 And pun = 0 And doblepun=0 And tres=0 And silen=1 And mas=0 Then
                                        Roll.trk(posn,(12 -nota +(estoyEnOctava -1) * 13)).dur = DUR + 45 'era dur
                                        Track(ntk).trk(posn,1).dur = DUR + 45
                                        '   print #1," NUCLEO GUARDO EN ROLL CON S DUR: ";DUR +27;" figura:";figura(DUR+27)
                                        incr=45
                                   End If
                                   
                                   If cuart=1 And pun = 0 And doblepun=0 And tres=0 And silen=1 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 54
                                        Track(ntk).trk(posn,1).dur = DUR + 54
                                        incr=45
                                   End If
                                   
                                   If cuart=0 And pun = 1 And doblepun=0 And tres=0 And silen=1 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 63
                                        Track(ntk).trk(posn,1).dur = DUR + 63
                                        incr=45
                                   End If
                                   If cuart=0 And pun = 0 And doblepun=1 And tres=0 And silen=1 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 72
                                        Track(ntk).trk(posn,1).dur = DUR + 72
                                        incr=45
                                   End If
                                   
                                   If cuart=0 And pun = 0 And doblepun=0 And tres=1 And silen=1 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 81
                                        Track(ntk).trk(posn,1).dur = DUR + 81
                                        incr=45
                                   End If
                                   
                                   ' -- fin 2do bloque  NOTAS+ LIGADAS mas=1 no deben seguir con || final secuencia
                                   
                                   If cuart=0 And pun = 0 And doblepun=0 And tres=0 And silen=0 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 90
                                        Track(ntk).trk(posn,1).dur = DUR + 90
                                        incr=90
                                        ''Print #1,"ACA ESTA >= 90 LOS LIGADOS VIENE CON DUR+ "; Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur
                                   End If
                                   
                                   
                                   If cuart=1 And pun = 0 And doblepun=0 And tres=0 And silen=0 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 99
                                        Track(ntk).trk(posn,1).dur = DUR + 99
                                        incr=90
                                   End If
                                   
                                   If cuart=0 And pun = 1 And doblepun=0 And tres=0 And silen=0 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 108
                                        Track(ntk).trk(posn,1).dur = DUR + 108
                                        incr=90
                                   End If
                                   
                                   If cuart=0 And pun = 0 And doblepun=1 And tres=0 And silen=0 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 117
                                        Track(ntk).trk(posn,1).dur = DUR + 117
                                        incr=90
                                   End If
                                   If cuart=0 And pun = 0 And doblepun=0 And tres=1 And silen=0 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 126
                                        Track(ntk).trk(posn,1).dur = DUR + 126
                                        incr=90
                                   End If
                                   '----- fin 3er bloque
                                   If cuart=0 And pun = 0 And doblepun=0 And tres=0 And silen=1 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 135
                                        Track(ntk).trk(posn,1).dur = DUR + 135
                                        incr=135
                                   End If
                                   
                                   If cuart=1 And pun = 0 And doblepun=0 And tres=0 And silen=1 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 144
                                        Track(ntk).trk(posn,1).dur = DUR + 144
                                        incr=135
                                   End If
                                   
                                   If cuart=0 And pun = 1 And doblepun=0 And tres=0 And silen=1 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 153
                                        Track(ntk).trk(posn,1).dur = DUR + 153
                                        incr=135
                                   End If
                                   
                                   If cuart=0 And pun = 0 And doblepun=1 And tres=0 And silen=1 And mas=1 Then
                                        Roll.trk(posn, (12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 162
                                        Track(ntk).trk(posn,1).dur = DUR + 162
                                        incr=135
                                   End If
                                   
                                   If cuart=0 And pun = 0 And doblepun=0 And tres=1 And silen=1 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 171
                                        Track(ntk).trk(posn,1).dur = DUR + 171
                                        incr=135
                                   End If
'---22-11-2026--------otro de tresillo todo tresillo con * o puntillo es la figura base sin tresillo
                                   If cuart=0 And pun = 1 And doblepun=0 And tres=1 And silen=0 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR 
                                        Track(ntk).trk(posn,1).dur = DUR 
                                        incr=0 
                                   End If
                                   If cuart=0 And pun = 1 And doblepun=0 And tres=1 And silen=1 And mas=0 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 45 
                                        Track(ntk).trk(posn,1).dur = DUR + 45
                                        incr=45
                                   End If
                                   If cuart=0 And pun = 1 And doblepun=0 And tres=1 And silen=1 And mas=1 Then
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur = DUR + 135 
                                        Track(ntk).trk(posn,1).dur = DUR + 135
                                        incr=135
                                   End If
'---------------------------------------------------

                                   ' volumen default según la duracion 07-12-2025
                                   Select CASE Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur
                                   Case 46 To  90  'silencios
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).vol=0
                                   Case 138 To 180  'silencios
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).vol=0
                                   Case Else
                                        Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).vol=80
                                        ''TOCAR LA NOTA ..CANCELA CON ENTADA DE DATOS EN CANCION NUEVA Y PISTA NUEVA
                                        '----------
                                        ''Print #1," 3702 posn ";posn
                                        ''Print #1,"PianoNota),pmTk(0).canalsalida,pmTk(0).portout ";PianoNota,pmTk(0).canalsalida,pmTk(0).portout
                                        AbrirPort()
                                        
                                        
                                        '  If NuevaCancion=SI Then cancela siempre ahora no se porque mierda
                                        '  Else
                                        ChangeProgram ( pmTk(0).patch, pmTk(0).canalsalida, pmTk(0).portout)
                                        Eco   (1,  pmTk(0).canalsalida,pmTk(0).portout)
                                        Chorus(1,  pmTk(0).canalsalida,pmTk(0).portout)
                                        pmTk(0).vol=70
                                        noteon(cubyte(PianoNota),70,pmTk(0).canalsalida,pmTk(0).portout,1,1)
                                        duracion(Timer, relDur(Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur) )
                                        ' PONEMOS VELOCIDAD DE CAIDA EN OFF 40 25-03-2026
                                        '''pmTk(0).vol=40
                                        noteoff(cubyte(PianoNota),40,pmTk(0).canalsalida,portout,1,1)
                                        
                                        '----------
                                        
                                   End select
                                   
                                   '------------------------------------------------------------------------
                                   ' SI EL USUARIO CARGO UNA DUR ENTRE 1 Y 90 LA DURACION TERMINA AHI NO HAY
                                   ' LIGADURA ERGO SE puede COLOCAR EL OFF DIVIDO LA DURACION POR EL TICK
                                   ' Y OBTENGO EL NRO DE POSICIONES ADELANTE DONDE OCURRE EL OFF DE ESA NOTA
                                   ' PARA ESTO EN VEZ DE CALCULAR SIEMPRE HARE UNA TABLA DE DUR VS NRO TICKS
                                   '  DurXTick SE LLAMARA
                                   ' registramos el off :
                                   ' sila duracion no es ligada el off temina en la duracion de esa sola nota
                                   ' buscamos la cantidad de posiciones segun esa dur
                                   '  si la dur es menor = 90 no es ligada, la posicion sera donde estoy
                                   ' mas la duracion o sea posn+ DurXtick(DUR)
                                   ''' la nota ya fue cargada antes en Roll ver mas arriba como  tambien el onoff=2
                                   '' >>>>>>>> CONTINUAMOS CARGA ----------------
                                   '' EN LAS NOTAS LIGADAS PONEMOS TODO 183 >>, ONOFF 1, 182 ||, AUNQUE SE QUE NO VAN AYUDA A SABER QUE
                                   '' EL ENGANCHE ES CORRECTO LIGADO Y SI EL USU NO PONE LA SIGUIENTE NOTA QUEDA
                                   '' COMO UNA NOTA SIMPLE SIN LIGAR AUNQUE ESTE MAL PERO HABRA UN OFF PARA EL SONIDO
                                   '' NOTA IMPORTANTE: Notapiano en Roll saldrá de la posicion en el vector
                                   '' luego no hace falta cargar la nota ..estoy poniendo 183 la verdad podria poner la nota,,
                                   '' En track si deberia poner la nota para el off1! vermos
                                   Dim As Integer DURAUX=Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur
                                   If DURAUX <= 90  Then 'caso 1) no ligado, I, L, W etc, viene algo que termina
                                        Print #1,"1) DUR <= 90 "
                                        If posnOffOld > 0 Then ' OK!! caso 4) previo llego un caso 2) ligado y luego ahora un 1) no ligado
                                             Print #1,"OK! 1A) DUR <= 90 posnOffOld > 0 DICE LIGADO "
                                             posnarranca=posn
                                             Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).onoff = 0 'borro el on 2 actual ya toco la anterior
                                             Roll.trk(posnOffOld,(12-nota +(estoyEnOctava -1) * 13)).onoff=0 'era 1 O 0
                                             Roll.trk(posnOffOld,(12-nota +(estoyEnOctava -1) * 13)).nota = 181 'borro el 183 anterior >>
                                             Roll.trk(posnOffOld,(12-nota +(estoyEnOctava -1) * 13)).dur = 0 'borro el 183 >>
                                             Roll.trk(posnOffOld+6,(12-nota +(estoyEnOctava -1) * 13)).dur = 0 'borro el 182 anterior fin secuencia
                                             Roll.trk(posnOffOld+6,(12-nota +(estoyEnOctava -1) * 13)).nota = 181 'borro el 182 anterior fin secuencia
                                             
                                             
                                             Track(ntk).trk(posnOffOld,1).onoff = 0 'sigue la duracion
                                             Track(ntk).trk(posn,1).nota = PianoNota
'--------------OJO PROBAR  O+   I  > EL I NO DEBE SOOOOOONAR PERO LO ESTA ESCRBIENDO  CON ONOFF=2
'--------------LO CORREGI PERO EN TRACK PARECE SOLO ESTABA MAL, EN CURSOR TRACK ESTABA BIEN
                                             Track(ntk).trk(posn,1).onoff = 0 ''' DECIA 2 <==== DEBERIA SER 0 !!! 14-09-2026
                                             posnOff=posn + DurXTick(DURAUX) -1'nuevo off porque dura mas
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).onoff=1
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).nota=183
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).dur=183
                                             
                                             ''  Print #1,"posn, DUR, DurXTick(DUR), posnoff "; posn, " ";DURAUX;" " ;DurXTick(DUR); " ";posnoff
                                             Track(ntk).trk(posnOff,1).nota = PianoNota '''14-10-025
                                             Track(ntk).trk(posnOff,1).dur = 183
                                             Track(ntk).trk(posnOff,1).onoff = 1
                                             posn=posnOff ''''+1
                                             
                                             
                                             ''  Print #1,"posn  "; posn
                                             If (posn > NroCol + InicioDeLectura) Then
                                                  InicioDeLectura=InicioDeLectura + NroCol
                                             End If
                                             If mas=0 And pasoZona1=0 Then '19-12-2025
                                                  Roll.trk(posnOff+6,(12-nota +(estoyEnOctava -1) * 13)).dur = 182
                                                  Track(ntk).trk(posnOff+6,1).dur= 182
                                             End If
                                             If pasoZona1=0 Then ' 15-05-2026
                                                  MaxPos=posnoff +6 ' la figura tiene 5 posiciones si pongo 1 o 2  se pisa
                                             Else
                                                  pasoZona1=posnOff
                                             End If
                                             pmTk(ntk).posn=posn
                                             pmTk(ntk).MaxPos=MaxPos
                                             notaOld = nota
                                             posnOffOld=0
                                        Else ' OK! 1) viene unan nota on y termina DUR <= 90 solita
                                              Print #1,"OK! 1B ) CASO DUR <= 90 posnOffOld = 0 NO LIGADO "
                                             posnarranca=posn
                                             posnOff=posn + DurXTick(DURAUX)  -1 '' caso 1) nada entes nada despues
                                             ''  Print #1," 1B1) posn, DUR, DurXTick(DUR), posnOff "; posn, " ";DURAUX;" " ;DurXTick(DUR);" ";posnOff
                                             posnOffOld=0
                                             ''For j As Integer=posn+6 To posnoff-6
                                             ''  Roll.trk(j,(12-nota +(estoyEnOctava -1) * 13)).dur=184
                                             ''Next j
                                             ''Print #1, "(NB,NA)12-nota +(estoyEnOctava -1) * 13 ",12-nota +(estoyEnOctava -1) * 13
                                             ''Print #1, "posnOff ",posnOff
                                             ''Print #1, "ubound 1 de Roll.trk ", UBound(Roll.trk, 1)
                                             ''Print #1, "lbound 1 de Roll.trk ", lBound(Roll.trk, 1)
                                             ''Print #1, "ubound 2 de Roll.trk ", UBound(Roll.trk, 2)
                                             ''Print #1, "lbound 2 de Roll.trk ", lBound(Roll.trk, 2)
                                             ''       fileflush(-1)
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).onoff=1
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).nota=183
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).dur=183
                                             
                                             Print #1," 1B2) puso nota 183 en posnOff ";posnOff  '97
                                             Track(ntk).trk(posn,1).nota = PianoNota
                                             Track(ntk).trk(posn,1).onoff = 2
                                             Track(ntk).trk(posnOff,1).nota = PianoNota
                                             Track(ntk).trk(posnOff,1).dur = 183
                                             Track(ntk).trk(posnOff,1).onoff = 1
                                             If mas=0 And pasoZona1=0 Then ' 19-12-2025
                                                  Roll.trk(posnOff+6,(12-nota +(estoyEnOctava -1) * 13)).dur = 182
                                                  Track(ntk).trk(posnOff+6,1).dur= 182
                                             End If
                                             posn=posnOff '''+1  ' por omision se va al fina de la duracion el usuario puede retroceder
                                             ''   If (posn > NroCol + InicioDeLectura) Then
                                             ''    InicioDeLectura=InicioDeLectura + NroCol
                                             ''   EndIf
                                             ''       Print #1,"1B3) posn, posnOff "; posn; " "; posnOff
                                             If pasoZona1=0 Then ' 15-05-2026
                                                  MaxPos=posnOff + 6
                                             Else
                                                  pasoZona1=posnOff
                                             End If
                                             pmTk(ntk).posn=posn
                                             pmTk(ntk).MaxPos=MaxPos
                                             notaOld = nota
                                             posnOffOld=0
                                        End If
                                        nroPartesNota=DurXTick(DUR)
                                        nroPartesNotaOld=nroPartesNota '01-11-2026 para backspace
                                   Else 'DUR > 90  ... caso 2) la nota ligada n+
                                         Print #1,"2 ) DUR > 90 , NOTA LIGADA "
                                        If posnOffOld > 0 Then 'caso 4 o 5 vino una n+ yluego n+ otra ligada
                                             ''   Print #1,"OK! 2A) DUR > 90 posnOffOld > 0 "
                                             Roll.trk(posnOffOld,(12-nota +(estoyEnOctava -1) * 13)).onoff=0 ' se borra el off 1 anterior
                                             Roll.trk(posn,      (12-nota +(estoyEnOctava -1) * 13)).onoff=0 ' se borra el off 2 actual
                                             Roll.trk(posnOffOld,(12-nota +(estoyEnOctava -1) * 13)).nota = 181 'borro el 183 anterior >>
                                             Roll.trk(posnOffOld,(12-nota +(estoyEnOctava -1) * 13)).dur = 0 'borro el 183 >> 
                                             Roll.trk(posnOffOld+6,(12-nota +(estoyEnOctava -1) * 13)).dur = 0 'borro el 182 anterior fin secuencia
                                             Roll.trk(posnOffOld+6,(12-nota +(estoyEnOctava -1) * 13)).nota = 181 'borro el 182 anterior fin secuencia
                                             
                                             
                                             
                                             Track(ntk).trk(posnOffOld,1).onoff = 0 'sigue la duracion se borra el 1
                                             posnOff=posnOffOld + DurXTick(DURAUX) -1
                                             
                                             ' ponemos el onoff 1 por si no se carga el siguiente pero en la carga de lsiguiente se
                                             ' borrar el onoff 1
                                             posnarranca=posn
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).onoff=1
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).nota=183
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).dur=183 '' o 0 ?
                                             Track(ntk).trk(posnOff,1).onoff = 1
                                             Track(ntk).trk(posnOff,1).nota = PianoNota
                                             Track(ntk).trk(posnOff,1).dur = 183
                                             
                                             posn=posnOff '''+1
                                             posnOffOld=posnOff
                                             If (posn > NroCol + InicioDeLectura) Then
                                                  InicioDeLectura=InicioDeLectura + NroCol
                                             End If
                                             If pasoZona1=0 Then ' 15-05-2026
                                                  MaxPos=posnOff +6
                                             Else
                                                  pasoZona1=posnOff
                                             End If
                                             pmTk(ntk).posn=posn
                                             pmTk(ntk).MaxPos=MaxPos
                                             notaOld = nota
                                             If mas=0 And pasoZona1=0 Then '19-12-2025
                                                  Roll.trk(posnOff+6,(12-nota +(estoyEnOctava -1) * 13)).dur = 182 'FIN DE SECUENCIA +6 POSICIONES
                                                  Track(ntk).trk(posnOff+6,1).dur= 182
                                             End If
                                             ' continua en otra nota n+ o termina en otra nota sin ligar,,
                                             
                                        Else
                                              Print #1," OK! CASO 2B) nota ligada sin historia DUR > 90 posnOffOld = 0 "
                                             posnOff=posn + DurXTick(DURAUX) -1 ' caso 1) nada entes ligada despues
                                             posnOffOld=0
                                             posnarranca=posn
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).onoff=1
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).nota=183
                                             Roll.trk(posnOff,(12-nota +(estoyEnOctava -1) * 13)).dur=183
                                             
                                             
                                             Track(ntk).trk(posn,1).nota = PianoNota
                                             Track(ntk).trk(posn,1).onoff = 2
                                             Track(ntk).trk(posnOff,1).nota = PianoNota
                                             Track(ntk).trk(posnOff,1).dur = 183
                                             
                                             Track(ntk).trk(posnOff,1).onoff = 1
                                             posn=posnOff '''+1
                                             If (posn > NroCol + InicioDeLectura) Then
                                                  InicioDeLectura=InicioDeLectura + NroCol
                                             End If
                                             If pasoZona1=0 Then  ' 15-05-2026
                                                  MaxPos=posnOff +6
                                             Else
                                                  pasoZona1=posnOff
                                             End If
                                             pmTk(ntk).posn=posn
                                             pmTk(ntk).MaxPos=MaxPos
                                             If mas=0 And pasoZona1=0 Then '19-12-2025
                                                  Roll.trk(posnOff+6,(12-nota +(estoyEnOctava -1) * 13)).dur = 182
                                                  Track(ntk).trk(posnOff+6,1).dur= 182
                                             End If
                                             ' la sihiiente terminaa o seguira la nota,,,
                                             posnOffOld=posnoff
                                             notaOld = nota
                                        End If
                                        nroPartesNota=DurXTick(DURAUX)
                                        nroPartesNotaOld=nroPartesNota '01-11-2026 para backspace
                                   End If
                                   ''19-12-2025 fix no borraba fin secuencia o borraba fin de nota , ok
                                   If nroPartesNota > 0 Then 'limpia entre el nacimiento y el muere de la duracion de la nota..eje kk
                                        For kk As Integer = posnarranca+1 To posnarranca + nroPartesNota -1
                                             If notaOld > 0  And Roll.trk(kk,(12-notaOld  +(estoyEnOctavaOld -1) * 13)).dur=182 Then ''viejo -> And notaOld <> nota   19-12-2025 test ok
                                                  Roll.trk(kk,(12-notaOld  +(estoyEnOctavaOld -1) * 13)).dur = 0
                                                  Roll.trk(kk,(12-notaOld  +(estoyEnOctava    -1) * 13)).dur = 0
                                                  
                                                  '   Print #1,"A) Roll.trk(kk,(12-notaOld  +(estoyEnOctavaOld -1) * 13)).nota ";Roll.trk(kk,(12-notaOld  +(estoyEnOctavaOld -1) * 13)).nota
                                                  '   Print #1,"A) Roll.trk(kk,(12-notaOld  +(estoyEnOctavaOld -1) * 13)).nota ";Roll.trk(kk,(12-notaOld  +(estoyEnOctavaOld -1) * 13)).nota
                                                  Roll.trk(kk,(12-notaOld  +(estoyEnOctavaOld -1) * 13)).nota = 181
                                                  Roll.trk(kk,(12-notaOld  +(estoyEnOctavaOld -1) * 13)).onoff = 0
                                                  '   Print #1,"B)Roll.trk(kk,(12-notaOld  +(estoyEnOctava -1) * 13)).nota ";Roll.trk(kk,(12-notaOld  +(estoyEnOctava -1) * 13)).nota
                                                  Roll.trk(kk,(12-notaOld  +(estoyEnOctava    -1) * 13)).nota = 181
                                                  Roll.trk(kk,(12-notaOld  +(estoyEnOctava    -1) * 13)).onoff = 0
                                             End If
                                        Next kk
                                        
                                        Dim As Integer noct,i ''oclog = 8 - (estoyEnOctava-1)
                                        ' barre solo vertical no la posicion
                                        For noct = desde To hasta
                                             For i= 0 To 11 ' gracias a esto anda acordes¿?
                                                  If i= 12 - nota  And noct = estoyEnOctava  Then
                                                       Continue For
                                                  Else
                                                       ' semitono ahroa va de 0 a 11 para Roll -> i-1 21-07-2021 jmg
                                                       ' si estoy en fin de sec 182-> nota=0 dur=182
                                                       For ll As Integer = posnarranca+1 To posnarranca + nroPArtesNota -1
                                                            If Roll.trk(ll,(i +(noct -1) * 13)).nota >= 0 And Roll.trk(ll,(i +(noct -1) * 13)).nota < 182  Then ' no borra 182
                                                                 '   print #1,"^^^^ cambia 0 en i";i; "octava "; noct
                                                                 'Print #1,"C)  Roll.trk(ll,(i +(noct -1) * 13)).nota ";  Roll.trk(ll,(i +(noct -1) * 13)).nota
                                                                 If pasoZona1=0 Then  ' 15-05-2026
                                                                      Roll.trk(ll,(i +(noct -1) * 13)).nota = 181
                                                                      Roll.trk(ll,(i +(noct -1) * 13)).dur  = 0
                                                                 End If
                                                            End If
                                                       Next ll
                                                  End If
                                             Next i
                                        Next noct
                                        ' para track permitir acordes no tiene sentido!! ???????????????
                                        For i=1 To lim2
                                             For ll As Integer = posnarranca+1 To posnarranca + nroPArtesNota -1
                                                  If Track(ntk).trk(ll,i).nota >= 0 And Track(ntk).trk(ll,i).dur <182    Then
                                                       '   print #1,"^^^^ cambia 0 en i";i; "octava "; noct
                                                       If pasoZona1=0 Then  ' 15-05-2026
                                                            Track(ntk).trk(ll,i).nota = 181
                                                            Track(ntk).trk(ll,i).dur  = 0
                                                       End If
                                                  End If
                                             Next ll
                                        Next i
                                        
                                        nroPartesNota=0
                                   End If
                                   ''pmTk(ntk).MaxPos=MaxPos '' 383
                                   ''If CANCIONCARGADA=TRUE And MaxPosTope < MaxPos Then ' 07-05-2026 383
                                   ''   MaxPosTope=MaxPos ''383
                                   ''  EndIf
                                   ' si es ligada se le sumara la nota que sigue ...> SEGUIR JMG
                                   ' SE BORRA LO ANTERIOR Y SE AGREGA OFF 1 EN EL NRO TOTAL DE POSICIONES
                                   ' DE LA LIGAA CON LA SIGUIENTE,,11 O 2 O 3 LAS QUE HALLA
                                   '------------------
                                   mel_undo_k = mel_undo_k + 1
                                   
                                   mel_undo(mel_undo_k).trk = ntk
                                   mel_undo(mel_undo_k).posn = posn  ''nota y onoff2
                                   mel_undo(mel_undo_k).onoff1 = posnOff
              
                                   'mel_undo(mel_undo_k).columna.pn = nR
                                   'mel_undo(mel_undo_k).columna.dur = DUR
                                   'mel_undo(mel_undo_k).columna.nota = nota
                                   
                                   
                                   ' ---fin 4to bloque -
                                   If GrabarPenta=1 And HabilitarMIDIIN > 0 Then
                                        Print #1," NUCLEO GUARDO DUR EN ROLL,NOTA, FIG ";DUR;" Pianonota ";Pianonota
                                        Print #1, "contid ";contid
                                   End If
                                   ' print #1," NUCLEOBUSC Y GREG EN POSIICON :" ;posn
                                   '  If DUR=64 Then
                                   '   Roll.trk((notaOld +(estoyEnOctava -1) * 13),posn).dur = 65
                                   '   DUR=0
                                   '  EndIf
                                   cuart=0:pun=0:doblepun=0:tres=0:silen=0:mas=0
                                   ' mayorDurEnUnaPosicion (posn) quedo <--defectuoso
                                   'If DUR >=1 And DUR <= 72 Then
                                   '-----   DUR = Roll.trk(posn,(12-nota +(estoyEnOctava -1) * 13)).dur
                                   
                                   '-----   calcCompas(posn,Roll) 'lrepeticion no espor calcCompas
                                   'EndIf
                                   '   rmerr = Err
                                   '  print #1,"Nucleo Error "; rmerr
                                   
                                   nota = 0
                                   
                                   '  If DUR= 181 Then ' PARA QUE SIRE ?? ME JODE LA ENTRADA
                                   '     DUR=0
                                   '  EndIf
                                   
                              Else ' edicion de nota anterior retroceso, concosco la posicion la octava
                                   'pero no la nota 1ero debo recuperar la nota, cursor lo sabe tomar de ahi
                                   'no puedo usar notaOld porque eso seria solo en el caso de que estaba editando
                                   ' para esa nota 1ero deberia oder moverme arribay bjo con el cursor para
                                   ' posicionarmeen una nota....ctrl-felcahs verticales ubicaran en cursor
                                   nota=0
                              EndIf   ' comentar el endif para teclado
                              nota = 0 '18-11-2021
                              'print " Roll ", Roll.trk(indice, posicion)
                              
                              ' mostrarla en la t del Roll en el indice correspondiente
                              ' ocalculo elindice en cada t y meto la nota o saco en t las otas
                              ' del vector Roll pra ello acaa la grabo enRoll
                         EndIf ''comentar el endif para teclado
                         RecalCompas(ritmo) ' 07-12-2025
                         ROLLCARGADO=TRUE ' 07-12-2025   no da play
                         NADACARGADO=FALSE ' 07-12-2025   no da play
                         nVerCifradoAcordes=3 ' 07-12-2025  no da play
                         ' correccion de loop octava jmg09-06-2021 , por ahora hasta encontar
                         ' la causa real preparado el corrector,pero encontre una causa veremos
                         'If estoyEnOctava <>octavaEdicion Then
                         '   octavaloop=octavaloop +1
                         'EndIf
                         'If octavaloop > 1000 Then
                         '   octavaEdicion=estoyEnOctava
                         'EndIf
                         ' ==============================================
                         ' CREACION DE SECUENCIA PARA TOCAR CON POCA CPU
                         '==============================================
                         ' notan vale 1 para toda la melodia cargada en Edit.
                         ' al cargar acorde notan cambiara de 2 a 12
                         ''  If  MaxPos > 1 Then
                         ''' crearsecuencia(track(ntk).trk(), posn,ntk) habilitar cuadno todo ande bie
                         ' en pausa secuecnia seria un pasopara crear un archivo midi de 1 track
                         ' o crear un [[[play mas sencillo]] y rapido
                         ''  EndIf
                         nota=0 '18-11-20201
                         
                         ''''Exit Do ' 09-01-22 probando no debe sali rdebe seguir chequeando
                         RecalCompas(ritmo) ''383
                    EndIf  ''' FIN ENTRADA NOTAS
                    
                    
               
               If GrabarPenta=1 And HabilitarMIDIIN > 0 Then
                    DUR=0
                    Dim As Integer ih1,ih2
                    ih1 = contid
                    For ih2= 1 To 3
                         duras(ih1,ih2).nota=0
                         duras(ih1,ih2).dura=0
                         duras(ih1,ih2).onoff=0
                         duras(ih1,ih2).velmidi=0
                         duras(ih1,1).nRk=0
                    Next ih2
                    numdurasmidi(ih1)=0
                    
               End If
               
               
               ''''Next ija
               
               If GrabarPenta=1 And HabilitarMIDIIN > 0 Then
                    Dim As Integer ih1,ih2
                    For ih1 = 1 To contid
                         For ih2= 1 To 3
                              duras(ih1,ih2).nota=0
                              duras(ih1,ih2).dura=0
                              duras(ih1,ih2).onoff=0
                              duras(ih1,ih2).velmidi=0
                              duras(ih1,1).nRk=0
                         Next ih2
                         numdurasmidi(ih1)=0
                         notamidi(ih1).nota=0
                         notamidi(ih1).dato1=0
                         notamidi(ih1).vel=0
                         notamidi(ih1).durk=0
                         
                    Next ih1
                    contid=0
                    DUR=0
                    
               End If
               
               ' fin correccion loop
               
               'If COMEDIT=FALSE then
               '  calcCompas(posn)
               ' EndIf
               
               '' 24-06-2021 espaciado de lineas (1)
               'If MultiKey(SC_CONTROL) And lockip=0  Then
               '    deltaip=0
               '    incWheel=0
               '    lockip=1
               '    Exit Do    '
               '
               'EndIf
               'If COMEDIT=FALSE Then '''HARIA FALTA COMEDIT FALSE ? CREO QUE NOORRERA EN TRUE?
               ' '' 24-06-2021 espaciado de lineas (1)
               '  If MultiKey(SC_CONTROL) And lockip=0  Then
               '    deltaip=0
               '    incWheel=0
               '    lockip=1
               '    Exit Do
               '
               '  EndIf
               'EndIf
               
               ' ///////////////////////////////////////////////////////////////////////////////////
               '-----------------------------SCREEN EVENT-------START -----------
               ' \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\
               ' para detectar mouse sin usar sdl.. parece que screen event es mas preciso que multikey
               ' multikey  es mas veloz pero cuesta ser preciso.....
               ' EL KEY PRESS POR PULSOS DE SCREENEVENT ES MAS VELOZ
               If (ScreenEvent(@e)) Then
                    
                    Select Case As Const e.type
                         ' ********************************************************************************
                         '===========================EVENT_WINDOW_GOT_FOCUS================================
                         ' ********************************************************************************
                    Case EVENT_WINDOW_GOT_FOCUS
                         fueradefoco=NO
                         
                         ' ********************************************************************************
                         '===========================EVENT_WINDOW_LOST_FOCUS=====================================
                         ' ********************************************************************************
                    Case EVENT_WINDOW_LOST_FOCUS
                         If play = SI Or playb=SI Or Cplay=sI Then ' fuera pero en play
                              fueradefoco=NO
                         Else     ' fuera de y sin play reducimos consumo CPU
                              'Print #1,"1-sleep "; timer
                              '  Sleep 20 '12-06-2022 lo puse denuevo
                              fueradefoco=SI
                         End If
                         
                         ' ********************************************************************************
                         '===========================EVENT_MOUSE_Exit=====================================
                         ' ********************************************************************************
                         ' 23-08-21 CPU consumo fuera de foco
                    Case EVENT_MOUSE_EXIT ' mouse fuera de pantalla del programa
                         If play = SI Or playb=SI Or Cplay=sI Then ' fuera pero en play
                              fueradefoco=NO
                         Else     ' fuera de y sin play reducimos consumo CPU
                              '  Print #1,"2-sleep ";timer
                              '   Sleep 20 '12-06-2022 lo puse denuevo
                              fueradefoco=SI
                         End If
                         ' ********************************************************************************
                         '===========================EVENT_MOUSE_BUTTON_PRESS==============================
                         ' ********************************************************************************
                         
                    Case EVENT_MOUSE_BUTTON_PRESS
                         ' el help de freebasic esta mal dice que button left es 0 y es 1 !!!! joder pero anda mejor
                         ' If e.button = 0 Then
                         '    MousePress = 1 ???
                         ' EndIf
                         ' If e.button = 2 Then  ' queda pro probar
                         '    MousePress = 2
                         ' EndIf
                         ' ********************************************************************************
                         '============================EVENT_MOUSE_MOVE=====================================
                         ' ********************************************************************************
                    Case EVENT_MOUSE_MOVE
                         MouseMove=1
                         ' ********************************************************************************
                         ' ====================EVENT_MOUSE_BUTTON_RELEASE ===========================
                         ' ********************************************************************************
                    Case EVENT_MOUSE_BUTTON_RELEASE  ' obtengoPosicion
                         '' MousePress = 0
                         If mousey < 50 And s5=2 Then
                              s5=0  ' necesita mas tiempo de cpu
                              Exit Do ' 07-10-2021
                         End If
                         If mousey < 50 And s3=2 Then ' 20-01-2022
                              s3=0
                              Exit Do
                         End If
                         ''PERTENECIA A TRASPONER GRUPO anda MEJOR SOLO PARA SUBIR NO BAJAR se elimina usar CTRL+click
                         If mousey > 50 And SelGrupoNota=2 And( MouseButtons And 1) Then
                              'vemos si se clickeo un lugar vacio lo que indicara el fin del grupo y el
                              'lugar donde se transportara las notas(funcion repetida en ctrl+click)
                             indicePos=(mousex- gap1 )/anchofig + posishow
                             mouseyOld=mousey
                             estoyEnOctava  =1 + (PianoNota -12 + nsE)/13
                             curpos=(mousex -gap1)/anchofig '''19-07-2025
                             
                             resultado= BuscarNota (1,curpos, nSE, 1)
                             notacur=CUByte(nSE)  
                         
                            If resultado = 1 Then
                               Print #1,"ES UN LUGAR VACION FIN DE GRUPO  ",curpos,notacur
                               SelGrupoNota=3
                         '     ' trasponer sigue en 1
                            EndIf
                         '
                         EndIf
                         ' ********************************************************************************
                         ' ============================== MOUSE WHEEL ===========================
                         ' ********************************************************************************
                    Case EVENT_MOUSE_WHEEL      ' <<<=== MOUSE WHEEL
                         ' new position & e.z
                         trasponer=0
                         
                         If comedit <> LECTURA Or play=SI Or playb=SI Or Cplay=SI Then
                              deltaz=1 ' no mostrar ayuda al pie del grafico roll
                         End If
                         If cargaCancion=CARGAR_NO_PUEDE_DIBUJAR Then ' 10-10-2021 durante al carga de cancion deshabilitamos
                              Exit Do
                         End If
                         posmouse = e.z
                         If posmouse <> posmouseOld Then
                              incWheel = posmouse - posmouseOld
                              posmouseOld = posmouse
                         End If
                         If lockip=0 Or lockip=2 Then
                              If incWheel > 0 Then
                                   If s2=0  Then
                                        s2=1
                                        BordeSupRoll = BordeSupRoll + inc_Penta
                                   End If
                                   If BordeSupRoll >= AltoInicial * 0.5   Then
                                        BordeSupRoll =  AltoInicial * 0.5
                                   End If
                                   
                              Else
                                   If s1=0  Then
                                        s1=1
                                        BordeSupRoll = BordeSupRoll - inc_Penta
                                   End If
                                   If BordeSupRoll <= - AltoInicial * 2.8  Then
                                        BordeSupRoll =  - AltoInicial * 2.8
                                   End If
                              End If
                         End If
                         ' ********************************************************************************
                    Case EVENT_KEY_PRESS    ' <======== KEY PRESS PULSO =====================================================
                         ' ********************************************************************************
                         If e.scancode = SC_TAB  And (instancia=ARG0_EN_LINEA Or instancia= ARG107_FICTICIO) And CANCIONCARGADA=TRUE   Or clickpista=1   Then
                              pulsotab=1
                              ''   thread3= threadcall TABTAB() '''GetCurrentThread()
                              '' esta table es distinta a la otra cual vale??
                              ' - 1: lowest
                              '  - between 2 and 15: below normal
                              '  - 16:  normal
                              '  - between 17 and 30: above normal
                              '  - 31: highest
                              '  - 32: time critical
                              ''SetThreadPriority(thread3 , 30 ) ''THREAD_PRIORITY_HIGHEST )
                              ''   ThreadWait thread3
                              Exit Do
                              
                         End If
                         If e.scancode=SC_BACKSPACE  And COMEDIT <> ENTRADA_NOTAS Then
                              pulsotab= -1
                              backspace=1
                              If pasoZona1 > 0 Then
                                   pasoZona1=pasoZona1Old
                              End If
                         End If
                         If e.scancode = SC_P   Then ' 
                  metronomo_si=0
                          terminar_metronomo=SI
                          disparo=0
                          Sleep 1 ' para que tome el terminar_metronomo ¿?
'-------------
                  PARAR_PLAY_MANUAL=SI
                            PARAR_PLAY_EJEC=SI
                            Sleep 20
                            playloop=NO:playloop2=NO
                            play=NO:Cplay=no:playb=No
                            playEj=NO
                            Cplay=NO
                            playb=NO
                            play=NO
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
                         STARTMIDI=0
                         s5=2 'necesita menos tiempo de procesamiento
                         End If
                         '/
                         '-------------------------------------------------------------------
                         'If e.scancode = 72 And trasponer=0  Then '<<<==== SC_UP sube por pulsos mas presicion'
                         '    deltaz=1
                         '    If (COMEDIT=LECTURA Or COMEDIT=ENTRADA_NOTAS)  And trasponer=0 Then ' incluye ctrl-n que puede cambiar en todas las octavas
                         '       If s2=0 Then
                         '          s2=1
                         '         'print #1,"pulso UP r 1 inc_penta"
                         '          BordeSupRoll = BordeSupRoll +   inc_Penta
                         '       EndIf
                         '       If BordeSupRoll >= AltoInicial * 0.5  Then
                         '          BordeSupRoll =  AltoInicial * 0.5
                         '       EndIf
                         '        Exit Do'
                         '
                         '   EndIf
                         ''''    If cursorVert=1 Or cursorVert=2 Then
                         ''''     notacur=notacur-1
                         ''''     If notacur < 1 Then
                         ''''      notacur=12
                         ''''     EndIf
                         ''''     Exit Do
                         ''''    EndIf
                         'EndIf
                         '------------------------------------------------
                         If e.scancode = &h41 Then ' <======= SC_F7
                              If COMEDIT=LECTURA Then
                                   ' MOVE VENTANA
                                   h=ALTO
                                   ScreenControl GET_WINDOW_POS, x0, y0
                                   ALTO = ALTO - inc_Penta
                                   If ALTO <= ALTO * 0.3 Then
                                        ALTO =  ALTO * 0.3
                                   End If
                                   '
                                   '    ScreenControl(fb.GET_WINDOW_HANDLE,IhWnd)
                                   '    Dim As hWnd hwnd = Cast(hwnd,IhWnd)
                                   MoveWindow( hWnd , X0 , (Y0+h-ALTO)\2, ANCHO - mxold,ALTO, TRUE )
                                   '' probar de usar SetWindowPos!!
                                   ''CON RESIZE DE WINDOWS9 ÑODRIA SER MAS FACIL....
                              End If
                              Exit Do
                         End If
                         '---------------------------------------------------
                         If e.scancode = &h42  Then ' <==== F8
                              If COMEDIT=LECTURA Then
                                   ' MOVE VENTANA
                                   Dim As Integer w,h
                                   h=ALTO
                                   ScreenControl GET_WINDOW_POS, x0, y0
                                   ALTO = ALTO + inc_Penta
                                   If ALTO >= altoInicial - 1  Then
                                        ALTO = altoInicial  - 1
                                   End If
                                   
                                   '  ScreenControl(fb.GET_WINDOW_HANDLE,IhWnd)
                                   
                                   '  Dim As hWnd hwnd = Cast(hwnd,IhWnd)
                                   MoveWindow( hWnd , X0, (Y0+ALTO-h)\2, ANCHO - mxold,ALTO, TRUE )
                                   
                              End If
                              Exit Do
                         End If
                         
                         '' If e.scancode = 67 Then ' <===== SC_F9
                         ''  font = font - 1
                         ''  Exit Do
                         '' EndIf
                         ''  If  e.scancode = 68 Then ' <====== F10 'no funciona no lodetecta !!
                         ''      font = font + 1
                         ''      Exit Do
                         ''  EndIf
                         ' -------------------------------
                         
                         '   If e.scancode = 83 Then '<====== SC_DELETE cambia a silencio o nada le suma 16+16 ver eso
                         
                         '        If borrar=1 Then
                         '          borrar=0
                         '          Exit Do
                         '       EndIf
                         '       If borrar=0 Then
                         '          borrar=1
                         '          Exit Do
                         '       EndIf
                         '   EndIf
                         '------------------------------------------------------
                         If e.scancode = SC_PAGEDOWN Then  ' PAGEDOWN 81 'FUNCIONARIA EN TODOS LOS COMEDIT
                              deltaz=1
                              If s13=0 Then
                                 s13=1 
                                BordeSupRoll = BordeSupRoll - inc_Penta * 11
                              EndIf
                              If BordeSupRoll <= - AltoInicial * 2.8 Then
                                   BordeSupRoll =  - AltoInicial * 2.8
                              End If
                              Exit Do
                         End If
                         '---------------------------------------------------
                         If e.scancode= SC_PAGEUP Then  'PAGEUP

                              deltaz=1
                              If s14=0 Then
                                 s14=1
                              BordeSupRoll = BordeSupRoll + inc_Penta * 11
                              EndIf
                              If BordeSupRoll >= AltoInicial * 0.5  Then
                                   BordeSupRoll =  AltoInicial * 0.5
                              End If
                              Exit Do
                              
                         End If
                         
                         '-----------------------------------------------------------------------
                         If e.scancode = SC_X Then ' 81 <==== SC_X ...fix
                              'corrige nota cambia duracion o agrega nota nueva, acorde melodia
                              ' solo debe funcionar con CTRL-M
                              If nroClick=DesplegarMenuModifClickDerecho Then
                                   curpos=curposClickDErecho
                              End If
                              If COMEDIT=MODIFICACION_INSERCION Then ' ver cursorVert2 archivo nuevo con espacios....sirve??
                                   cambiadur = 1    ' usando 1 a 8,, para silencios esta delete verificarlo!! 03-05-2025
                              End If
                              Exit Do
                         End If
                         
                         '-----------------------------------------------------------------------
                         If e.scancode = SC_INSERT And insert=0  Then '34 <===== SC_INSERT con comedit=true
                              ' solo valido con CTRL-M
                              If COMEDIT=MODIFICACION_INSERCION Then
                                   ' solo tiene sentido insertar en lo echo y en cursor libre
                                   insert=1 ' comienzo hbilito el I para insertr nota por nota
                                   indaux=0
                                   '  print #1,">>>SC_INSERT ajust STARTINSERT ", StartInsert
                                   '  If indaux=0 Then ' no haria falta todas las demas inserciones se deben
                                   'hacer con I no volver a repetir SC_INSERT sino se pulso SC_END
                                   '   StartInsert = posicion + curpos  ' guardo sin modificar el comienzo xxx ok
                                   '  EndIf
                                   '  print #1,">>>SC_INSERT  despues ajuste STARTINSERT ", StartInsert
                                   '''Erase (RollAux.trk) ' borro lo que habia en el auxiliar
                                   ReDim (RollAux.trk) ( 1 To CantTicks, NB To NA )
                                   '''Erase (notasInsertadas)
                                   ReDim notasInsertadas (1 To 1500)
                                   notins=0
                                   '  print #1, ">>>SC_INSERT insert indaux borro RollAux.trk: ",insert,indaux
                                   'sigue el proceso en RollSub->sub cursor
                              End If
                         End If
                         '------------------------------------------------------------
                         If e.scancode = SC_I And insert=1 And COMEDIT=MODIFICACION_INSERCION Then
                              insert=2 ' habilito cursor para que ingrese
                              '  print #1, "-----SC_I -> insert,indaux : ",insert,indaux
                         End If
                         '------------------------------------------------------------------
                         If e.scancode = SC_END Then ' mueve insercion, podria usarse para ELIMINAR Probar
                              If backspace=1 Then
                                   Dim As Integer i, y
                                   For y=posishow To MaxPos
                                        For i=NB To NA
                                             Roll.trk(y,i).nota=0
                                             Roll.trk(y,i).dur=0
                                             Roll.trk(y,i).onoff=0
                                             Roll.trk(y,i).pan=0
                                             Roll.trk(y,i).vol=0
                                             Roll.trk(y,i).pb=0
                                             Roll.trk(y,i).inst=0
                                        Next i
                                   Next y
                                   MaxPos=posishow+1 'jmg 03-04-2021
                                   posn=posishow
                                   Roll.trk(MaxPos,nR).dur=182 '  jmg
                                   Roll.trk(MaxPos,nR).nota=0
                                   RecalCompas(ritmo)
                                   backspace=0
                                   DUR=0
                                   nota=0
                                   Exit Do
                              End If
                              '01-07-2021 hubo una cancelacion en ctrl-m al pulsar FIN en el teclado con
                              ' con And insert=2 se soluicona pero no se si es funcional para el insert verificar
                              If COMEDIT=MODIFICACION_INSERCION And insert=2 Then ' solo válido con Ctrl-M 30-06-2021
                                   ' no mas reemplazos
                                   insert=3
                                   'la duracion DUR no hace falta guardarla va cambiando pero almacenando em
                                   'Cantinserciones con sus ticks mas adelante en el proceso DurXTick(DUR)
                                   Print #1, "-----SC_END StartInsert,indaux,insert,nota: ",StartInsert,indaux,insert,nota
                                   Print #1,"indaux no deberia valer cero !!!! es global "
                                   
                                   moveresto ()
                                   '  param : posicion comienzo (fijo), indice incremental para el aux
                                   ' ,insert comando habilitado = 1
                                   '  insert 3 fin reemplazos comienzo de move total
                                   insert=0:indaux=0
                                   RecalCompas(ritmo) '''''calcCompas(posn) '' mayorDurEnUnaPosicion (posn)
                              End If
                         End If
                         '-------------------------------------------------------------------------------------
                         If e.scancode = SC_LEFT Then
                              deltaz=1
                              If DUR > 0 And DUR <= 180 Then
                                   deltax=  DurXTick(DUR)
                              Else
                                   deltax=1
                              End If
                              'MOVER ROLL IZQUIERDA NO CURSOR
                              If COMEDIT=LECTURA Then
                                   Dim kNroCol As Integer ' cntidad de scroll de 66
                                   posicion = posicion - deltax ' UNA semi FUSA
                                   kNroCol= Int(posicion/NroCol)
                                   If  kNroCol > 0 And (posicion = NroCol*kNroCol)  Then
                                        iniciodelectura = iniciodelectura - NroCol
                                   End If
                                   If iniciodelectura < 0 Then
                                        iniciodelectura = 0
                                   End If
                                   If posicion < 1 Then
                                        posicion = 1
                                   End If
                                   ''mueveHorizontalmayor50=1
                                   '' menuNew=2
                              Else
                                   
                                   curpos = curpos - deltax ' <=== MOVER CURSOR IZQ
                                   If curpos < 0 Then
                                        curpos = 0
                                   End If
                                   
                              End If
                              GetMouse mouseX, mouseY, , MouseButtons
                              menu(c,cm, posicion,menuNro, Roll,ubiroll,ubirtk)
                              Exit Do
                              
                         End If
                         
                         '----------------------------------------------------------------
                         If e.scancode = SC_RIGHT Then
                              ''Print #1,"ENTRA POR ACA SOLO ???"
                              deltaz=1
                              If DUR > 0 And DUR <= 180 Then
                                   deltax=  DurXTick(DUR) ' 1 a 9 solamente
                              Else
                                   deltax = 1 'si dur=0 o 181 => delta = 1 se mueve de a un tick!
                              End If
                              
                              If COMEDIT=LECTURA Then
                                   posicion = posicion + deltax ' UN Tick
                                   kNroCol= Int(posicion/NroCol)
                                   If  (kNroCol > 0) And (posicion = NroCol * kNroCol) And (posicion < MaxPos)Then
                                        iniciodelectura = iniciodelectura +  NroCol
                                        If inicioDeLEctura > MaxPos Then
                                             inicioDeLEctura = inicioDeLEctura -NroCol
                                        End If
                                   End If
                                   If posicion > MaxPos -1  Then
                                        posicion = MaxPos -1
                                   End If
                                   
                              Else
                                   ' esta curpos en el nuevo criterio funcionara para ctrl-N  y ctrl-M pero no para ctrl-O
                                   '
                                   If COMEDIT<>ENTRADA_NOTAS Then
                                        curpos= curpos + deltax ' mueve cursor cuando Roll se detiene (posicion)
                                        If curpos > NroCol  Then
                                             curpos = NroCol
                                        End If
                                   Else   '''ENTRADA_NOTAS
                                        If pasoZona1 > 0 And pasoZona1Old > 0 Then
                                             pasoZona1=pasoZona1 + (pasoZona1-pasoZona1Old)
                                        End If
                                   End If
                              End If
                              GetMouse mouseX, mouseY, , MouseButtons
                              menu(c,cm, posicion,menuNro, Roll,ubiroll,ubirtk)
                              
                              Exit Do
                         End If
                         
                         If e.scancode= SC_F2  And lockfont=0 Then
                              ' escala = escala - 0.01
                              
                              anchofig=anchofig - anchofig/10
                              gap1= anchofig * 6  ' porque tanto era 20
                              gap1 = gap1 + 1
                              gap2= (914 * gap1) /1000 ' 74 default
                              gap3= (519 * gap1) /1000 ' 42 default
                              
                              NroCol =  (ANCHO / anchofig ) + 4
                              
                              
                              lockfont=1
                              nanchofig=anchofig
                              ANCHO3div4 = ANCHO *3 / 4
                              Exit Do
                         End If
                         If e.scancode= SC_F3  And lockfont=0 Then
                              anchofig=anchofig + anchofig/10
                              gap1= anchofig * 6 ' era porque tanto 20 '81 default
                              gap1=gap1 - 1
                              gap2= (914 * gap1) /1000 ' 74 default
                              gap3= (519 * gap1) /1000 ' 42 default
                              
                              NroCol =  (ANCHO / anchofig ) + 4
                              
                              lockfont=1
                              nanchofig=anchofig
                              ANCHO3div4 = ANCHO *3 / 4
                              Exit Do
                         End If
                         '----------------------------------------------------------
                         'If e.scancode = 80 And trasponer= 0 Then  ' < sc_down pulso
                         '     deltaz=1
                         '     ''If cursorVert=1 Then
                         '     ''   notacur = notacur + 1
                         '     ''   If notacur > 12 Then
                         '     ''     notacur=1
                         '     ''   EndIf
                         '     ''EndIf
                         '     If COMEDIT=LECTURA Or COMEDIT=ENTRADA_NOTAS   Then
                         '          If s1=0 Then
                         '               s1=1
                         '               Print #1,"pulso down screeevent"
                         '               BordeSupRoll = BordeSupRoll - 2 * inc_Penta
                         '          End If
                         '          If BordeSupRoll <= - AltoInicial * 2.8  Then
                         '               BordeSupRoll =  - AltoInicial * 2.8
                         '          End If
                         '     End If
                         '  If COMEDIT=MODIFICACION_INSERCION  Or COMEDIT=MODIFICACION_COLUMNA And trasponer= 0 Then 'ctrl-m o ctrl-o, ctrl-n no
                         '     notacur = notacur + 1
                         '     If notacur > 12 Then
                         '       notacur=1
                         '     End If
                         '     cambiadur=0
                         '     Sleep 50
                         '     Exit Do
                         '  End If
                         '     
                         '     Exit Do
                         'End If

                         
                         ' ********************************************************************************
                         '=============PULSAR MUCHO TIEMPO ======= REPEAT ==================================================
                         ' **********************************************************************************
                    Case EVENT_KEY_REPEAT
                         If e.scancode=SC_BACKSPACE And backspace=0 And  COMEDIT <> ENTRADA_NOTAS Then
                              pulsotab= -1
                              backspace=1
                              If pasoZona1 > 0 Then
                                   pasoZona1=pasoZona1Old
                              End If
                              
                         End If
                         
                         'If e.scancode = 72  And trasponer= 0 Then ' <======= SC_UP
                         '     deltaz=1
                         '     If (COMEDIT=LECTURA Or COMEDIT=ENTRADA_NOTAS ) And trasponer=0 Then
                         '          If s2=0 Then
                         '               s2=1
                         '               '     print #1,"pulso UP screenevent 2 inc_Penta"
                         '               BordeSupRoll = BordeSupRoll +   2 * inc_Penta
                         '          End If
                         '          If BordeSupRoll >= AltoInicial * 0.5  Then
                         '               BordeSupRoll =  AltoInicial * 0.5
                         '          End If
                         '          Exit Do
                         '     End If
                         '     If COMEDIT=MODIFICACION_INSERCION Or COMEDIT=MODIFICACION_COLUMNA  Then
                         '          notacur=notacur-1  ' funcionara con ctrl-m y ctrl-o pero no para ctrl-N
                         '          If notacur < 1 Then
                        '                notacur=12
                        '           End If
                        '           Exit Do
                        '      End If
                        ' End If
                         '----------------------------------------------------------
                        ' If e.scancode = 80 And trasponer= 0 Then  ' <===== SC_DOWN repeat
                        '      deltaz=1
                        '      ''If cursorVert=1 Then
                        '      ''   notacur = notacur + 1
                        '      ''   If notacur > 12 Then
                        '      ''     notacur=1
                        '      ''   EndIf
                        '      ''EndIf
                        '      If COMEDIT=LECTURA Or COMEDIT=ENTRADA_NOTAS   Then
                        '           If s1=0 Then
                        '                s1=1
                        '                Print #1,"pulso down screeevent"
                        '                BordeSupRoll = BordeSupRoll - 2 * inc_Penta
                        '           End If
                        '           If BordeSupRoll <= - AltoInicial * 2.8  Then
                        '                BordeSupRoll =  - AltoInicial * 2.8
                        '           End If
                        '      End If
                        '   If COMEDIT=MODIFICACION_INSERCION  Or COMEDIT=MODIFICACION_COLUMNA And trasponer= 0 Then 'ctrl-m o ctrl-o, ctrl-n no
                        '      notacur = notacur + 1
                        '      If notacur > 12 Then
                        '        notacur=1
                        '      End If
                        '      cambiadur=0
                        '      Sleep 50
                        '      Exit Do
                        '   End If
                        '      
                        '      Exit Do
                        ' End If
                         '----------------------------------------------------------
                         If e.scancode = 75 Then ' <=====  SC_LEFT repeat
                              deltaz=1
                              If DUR > 0 And DUR <= 180 Then
                                   deltax=  DurXTick(DUR) ' 1 a 9 solamente
                              Else
                                   deltax=1
                              End If
                              'MOVER ROLL IZQUIERDA NO CURSOR
                              If COMEDIT=LECTURA Then
                                   Dim kNroCol As Integer ' cntidad de scroll de 66
                                   posicion = posicion - deltax ' UNA semi FUSA
                                   kNroCol= Int(posicion/NroCol)
                                   If  kNroCol > 0 And (posicion = NroCol*kNroCol)  Then
                                        iniciodelectura = iniciodelectura - NroCol
                                   End If
                                   If iniciodelectura < 0 Then
                                        iniciodelectura = 0
                                   End If
                                   If posicion < 1 Then
                                        posicion = 1
                                   End If
                                   ''mueveHorizontalmayor50=1
                                   '' menuNew=2
                              Else
                                   '    If s9=0 Then
                                   '       s9=1
                                   curpos = curpos - deltax ' <=== MOVER CURSOR IZQ
                                   If curpos < 0 Then
                                        curpos = 0
                                   End If
                                   '    EndIf
                              End If
                              GetMouse mouseX, mouseY, , MouseButtons
                              menu(c,cm, posicion,menuNro, Roll,ubiroll,ubirtk)
                              Exit Do
                              
                              
                         End If
                         
                         If e.scancode = 77 Then ' <======= SC_RIGHT repeat
                              deltaz=1
                              If DUR > 0 And DUR <= 180 Then
                                   deltax=  DurXTick(DUR) ' 1 a 9 solamente
                              Else
                                   deltax = 1 'si dur=0 => delta = 1 se mueve de a un tick!
                              End If
                              
                              If COMEDIT=LECTURA Then
                                   posicion = posicion + deltax ' UN Tick
                                   kNroCol= Int(posicion/NroCol)
                                   If  (kNroCol > 0) And (posicion = NroCol * kNroCol) And (posicion < MaxPos)Then
                                        iniciodelectura = iniciodelectura +  NroCol
                                        If inicioDeLEctura > MaxPos Then
                                             inicioDeLEctura = inicioDeLEctura -NroCol
                                        End If
                                   End If
                                   If posicion > MaxPos -1  Then
                                        posicion = MaxPos -1
                                   End If
                                   
                              Else
                                   ' esta curpos en el nuevo criterio funcionara para ctrl-N  y ctrl-M pero no para ctrl-O
                                   '
                                   '       If s9=0 Then
                                   '          s9=1
                                   curpos= curpos + deltax ' mueve cursor cuando Roll se detiene (posicion)
                                   If curpos > NroCol  Then
                                        curpos = NroCol
                                   End If
                                   ''      EndIf
                              End If
                              GetMouse mouseX, mouseY, , MouseButtons
                              menu(c,cm, posicion,menuNro, Roll,ubiroll,ubirtk)
                              Exit Do
                              
                         End If
                         
                         If e.scancode = &h41 Then ' <============ SC_F7
                              
                              If COMEDIT=LECTURA Then
                                   ' MOVE VENTANA
                                   h=ALTO
                                   ScreenControl GET_WINDOW_POS, x0, y0
                                   ALTO = ALTO - inc_Penta
                                   If ALTO <= ALTO * 0.3 Then
                                        ALTO =  ALTO * 0.3
                                        
                                   End If
                                   '
                                   '   ScreenControl(fb.GET_WINDOW_HANDLE,IhWnd)
                                   '   Dim As hWnd hwnd = Cast(hwnd,IhWnd)
                                   MoveWindow( hWnd , X0 , (Y0+h-ALTO)\2, ANCHO - mxold,ALTO, TRUE )
                                   
                              End If
                              
                              Exit Do
                         End If
                         
                         If e.scancode = &h42  Then ' <============  F8
                              If COMEDIT=LECTURA Then
                                   
                                   ' MOVE VENTANA
                                   Dim As Integer w,h
                                   
                                   h=ALTO
                                   ScreenControl GET_WINDOW_POS, x0, y0
                                   ALTO = ALTO + inc_Penta
                                   If ALTO >= altoInicial - 1  Then
                                        ALTO = altoInicial  - 1
                                   End If
                                   
                                   MoveWindow( hWnd , X0, (Y0+ALTO-h)\2, ANCHO - mxold,ALTO, TRUE )
                                   
                              End If
                              
                              Exit Do
                         End If
                         'If e.scancode = 77  Then ' <======== RIGHT REPEAT
                         ' If  mouseY < 50  Then ' seleccion de menu, mouse sobre cinta + teclas
                         '  menuNro=menuNro+1
                         '  If menuNro > 3 Then
                         '   menuNro=0
                         '   menuNew=0
                         '  EndIf
                         '  menuNew=menuNro
                         '  Exit Do
                         ' Else
                         ' 'kNroCol cantidad scroll de NrocOL)
                         '  If COMEDIT = FALSE Then
                         '   posicion = posicion + 1
                         '   kNroCol= Int(posicion/NroCol)
                         '   If  (kNroCol > 0) And (posicion = NroCol * kNroCol) And (posicion < MaxPos)Then
                         '    iniciodelectura = iniciodelectura +  NroCol
                         '    If inicioDeLEctura > MaxPos Then
                         '     inicioDeLEctura = inicioDeLEctura -NroCol
                         '    EndIf
                         '   EndIf
                         '   If posicion > MaxPos -1  Then
                         '    posicion = MaxPos -1
                         '   EndIf
                         '  Else
                         '   curpos= curpos + 1 ' mueve cursor cuando Roll se detiene (posicion)
                         '   If curpos > NroCol  Then
                         '    curpos = NroCol
                         '   EndIf
                         '
                         '  EndIf
                         '
                         '  Exit Do
                         ' EndIf
                         'EndIf
                         '   escala = escala + 0.1
                         'If e.scancode = 75  Then '  <========== LEFT REPEAT
                         ' If  mouseY < 50  Then  ' seleccion de menu
                         '  menuNro=menuNro - 1
                         '  menuNew=menuNro
                         '  If menuNro < 0 Then
                         '   menuNro=3
                         '   menuNew=3
                         '  EndIf
                         '  While Inkey <> "": Wend
                         '
                         '  Exit Do
                         ' Else
                         '  'MOVER ROLL IZQUIERDA NO CURSOR
                         '  If COMEDIT = FALSE Then
                         '   Dim kNroCol As Integer ' cntidad de scroll de 66
                         '   posicion = posicion - 1
                         '   kNroCol= Int(posicion/NroCol)
                         '   If  kNroCol > 0 And (posicion = NroCol*kNroCol)  Then
                         '    iniciodelectura = iniciodelectura - NroCol
                         '   EndIf
                         '   If iniciodelectura < 0 Then
                         '    iniciodelectura = 0
                         '   EndIf
                         '   If posicion < 1 Then
                         '    posicion = 1
                         '   EndIf
                         '
                         '  Else
                         '   curpos = curpos - 1 ' <=== MOVER CURSOR IZQ
                         '   If curpos < 0 Then
                         '    curpos = 0
                         '   EndIf
                         '
                         '  EndIf
                         '
                         '  Exit Do
                         ' EndIf
                         'EndIf
                    Case EVENT_KEY_RELEASE
                         ' -----------
                         ' arriba de todo ponemos deteccion de teclas sin exit do para que siga..
                         scan_alt=1
                         deltaz=0
                         '---------------------------------------
                         
                    End Select
               EndIf ' <= ScreenEvent(@e) END EVENTOS DE E Y MULTIKEY VAROS ESTAN AHI
               ''If COMEDIT=FALSE Then ''HACE FALTA?
               ' NO HACE FALTA SINO DEBERIAMSO AJUSTAR EL INTERLINEADO AL DEFAULT Y DEBERIAMOS REPETOR
               ' EL SELECT CASE INICIAL DE ROOLLOOP O SEA ESTO FUNCIONE EN CONTROL-M TAMBIEN POR COMODIDAD EL USUARIO
               ' EL CAMBIO DE FONT PARA CONTROL-M JODE SACAMOS TAMBIEN
               ' --------------
               ' 24-06-2021 espaciado de lineas (2)
               ' If MultiKey(SC_CONTROL) And lockip=1 And cargacancion=0 Then
               '    If incWheel < 0 Then
               '       deltaipf=deltaipf + 1
               '    EndIf
               '    If Incwheel > 0 Then
               '       deltaipf=deltaipf - 1
               '    EndIf
               '      deltaip=deltaipf
               '      incWheel=0
               '   ' ojo con los Exit Do si por defautl entra al if y hace exit do
               '   ' nunca ejecuta GetMouse y no anda el mouseButtons and 1 o sea el click
               '
               ' EndIf
               
               
               '-------------------------------------END SCREENEVENT ----------
               
               ' ====> TRABAJO CON MOUSEX Y MOUSEY
               '-------------------------------------------------------------------
               If cargacancion=NO_CARGAR_PUEDE_DIBUJAR  Then ' evita flickr por carga de cancion
                    GetMouse mouseX, mouseY, , MouseButtons   ' <=======  CLICK EVENTOS
               End If
               ' BASICO DE TIPOS DE EDICION O LECTURA A MODIFICAR SEGUN ESTE CRITERIO NUEVO 20-05-2025
               ' cursorVert = 0 +  cursorHori = 0 + COMEDIT=FALSE  LECTURA
               ' cursorVert = 0 +  cursorHori = 0 + COMEDIT=TRUE   ENTRADA DE NOTA MANUAL SIEMPRE AL FINAL DE LA SECUENCIA
               ' cursorVert = 1 +  cursorHori = 1 + COMEDIT=TRUE   CTRL-M MODIFICACION INSERCION CON X AL FINAL
               ' cursorVert = 0 +  cursorHori = 2 + COMEDIT=TRUE   CTRL-N MODIFICACION INSERCION SIN X CON NOTA CDEFGAB
               ' cursorVert = 3 +  cursorHori = 0 + COMEDIT=TRUE   CTRL-O MODIFICACION DE COLUMNAS O ACORDES
               ' EL 1 Y 2 CAMBIAREMOS POR CONSTANTES ? veremos
               ' algo mas basico
               ' en cursor ctrl-m con la mano movemos el cursor vertical y horizontal
               ' o sea cursorVert=1 y cursorHori=1, ctrl-m=1
               ' en ctrl-N el cursor manualmente se mueve en horizontal o sea cursorHori=2 ctrl-N=2
               ' pero cursorVert=0 no lo mueven las flechas solo la nota pulsada CDEFGAB o elegida de menu contextual
               
               ' si no muevo horizontal pero si vertical seria cursorHori=0 cursorVert=3 podria ser
               ' para una columna y la posicion seria dada por el proximo comienzo de nota pulsando
               ' SC_LSHIFT And SC_RIGHT o SC_LEFT   ¿? se llamaria ctrl-O
               
               
               
               '******************************************************************************
               ' **********************<<<<< COMEDIT<>LECTURRA TRUE EDICION >>>>>>>> *******************
               '******************************************************************************
               
               '------- MENU CLICK EDIT PARA ENTRAR EN <<<<< COMEDIT = TRUE EDICION >>>>>>>>
               ' COMEDIT TRUE PARA INGRESO DE NOTAS NUEVAS TIENE cursorVert=0 Y cursorHori=0
               If (mouseY >= edity1 ) And (mouseY <= edity2) Then ' entre 1 y 50 de y
                    If (mouseX >= 36) And (mouseX <= 70) And (menuNro=PARAMETROS_ROLL Or menuNew=PARAMETROS_ROLL)  Then
                         ' =====> EDIT <=== de para metros color blanco solo para ver parametros
                         'SI ADEMAS SE USA CTRL-M SE PUEDE modificar ,agregar acordes e insertar
                         ' 1 o varias notas en forma horizontal siemrpe la misma nota
                         ' para acorde usar modificar SC_X
                         
                         menuMouse = 0
                         ' ------ 04-03-21 aca siempre es edicin nueva no modificcion, o solo lectura
                         ' no hay ningun tipo de edicion todavia
                         agregarNota = AGREGAR
                         menuMouse = 0
                         carga=0
                         '-----fin 2609 referencia de busqueda
                         '''If MouseButtons And 1 Then ' <========= EDICION SOLO INGRESO DE NOTAS NUEVAS
                         If MouseButtons And 1 And cierroedit= 0 Then ' no se si funciona mejor lo dejaremos un tiempo
                              cierroedit=1 ' no permite modificar mas que una vez
                              If s3 = 0  Then
                                   COMEDIT=ENTRADA_NOTAS  ' EDIT SE PONE EN VERDE PARA ENTRAR NOTAS NUEVAS AL FINAL DE LA SECUENCIA
                                   '      If CANCIONCARGADA=TRUE Then ''13-05-2026 tratamos de remedar una edicion aislada sin cancion
                                   '         MaxPos=pmTk(ntk).MaxPos ''13-05-2026 tomo el maxpos de esa pista
                                   '         posn=MaxPos-6  ''13-05-2026
                                   '       EndIf
                                   'print #1, "INVESTIGO COMEDIT ENTRO X TRUE EN MAIN S3: ",S3
                                   ''font = 18 SACAMOS AHORA ESTO LO MANEJA MENU
                                   ''' curpos=0 JMGJMG25FEB
                                   '''guardopos=posicion
                                   
                                   Print #1,"Pulso boton Edit 1) s3, guardopos ",s3, guardopos
                                   If  GrabarPenta=1 And metronomo_si=3 Then
                                        terminar_metronomo=0
                                        
                                        Dim As Integer im=0
                                        For im=1 To 4
                                             noteon(60,60,1,0,1,1)
                                             noteoff(60,0,1,0,1,1)
                                             duracion(Timer, (60/(tiempoPatron*PPQN)) / FactortiempoPatron)
                                        Next im
                                        threadmetronomo = ThreadCall metronomo()
                                        contcode =0 ' para detectar 1er nota de midiin porque no envia 144 la 1era vez solo 128!!
                                        
                                   End If
                                   ''mayorDurEnUnaPosicion (posn)
                                   '' calcCompas(pos)
                                   s3 = 1
                                   controlEdit=0
                                   posishow=posicion
                                   Exit Do
                              Else
                                   If s3=1 Then ' VIENE DE COMEDIT=TRUE PASAMOA A FALSE
                                        '        If CANCIONCARGADA=TRUE Then ''13-05-2026 volvemos a ala MKAxPosTope de toda la cancion
                                        '           MaxPos=maxposTope ''13-05-2026
                                        '           posn=MaxPos-6  ''13-05-2026
                                        '        EndIf
                                        COMEDIT=LECTURA '': s3 = 0 ' solo LECTURA 06-12-2021
                                        Print #1, "INVESTIGO COMEDIT ENTRO X FALSE EN MAIN S3: ",S3
                                        'posicion= posicion + curPOS ' estaba mal no va 3-3-21 jmg
                                        
                                        If  GrabarPenta=1 Or  metronomo_si=0 Then
                                             terminar_metronomo=1
                                        End If
                                        If play=NO Then
                                             ' Print #1,"2) s3, guardopos ",s3, guardopos
                                             ''           posicion=guardopos
                                             '''posicion = posicion + curpos ' 15-09-2021 jmgjmg ok mejoró
                                             '           curpos=0
                                             controlEdit=0 'jmg 09-06-2021
                                             nota=0
                                             ''posicion=posicion - NroCol/2
                                             s5=2 ' se requiere menos tiempo de cpu
                                             If posicion < 1 Then
                                                  posicion = 0 ' 20-01-2022 jmg a testear pase a1 y dibuja mal
                                             End If
                                             '  posishow=posicion
                                        End If
                                        s3=2 '1) EDIT PARAMETROS,2) UNCLICK VERDE ENTRA NOTAS NUEVAS COMEDIT=TRUE,3) OTRO CLICK COMEDIT=FALSE S3=2
                                        ' VOVLEMOS A MOSTRAR LOS PARAMETROS, PERO YA NO SE PUEDE VOLVER A COMEDIT=TRUE SOLO A MENU PRINCIPAL CON alt_m
                                        Exit Do
                                   End If
                              End If
                         End If
                    End If
                    ' If S3=2 Then
                    '   mouse_event MOUSEEVENTF_ABSOLUTE + MOUSEEVENTF_LEFTDOWN, 900, 25, 0, 0
                    '   mouse_event MOUSEEVENTF_ABSOLUTE + MOUSEEVENTF_LEFTUP, 900, 25, 0, 0
                    '   menuNEW = 0
                    ' EndIf
                    ' RESIZE OCULTADO TAL VEZ SEA UNA OPCION EN OTRA VERSION O USAR SIN FRAME
                    ' O CON FRAME SEGUN EL GUSTO DEL USU AUNQUE NO ES PEFECTO EL RESIZE TIENE
                    ' SUS VENTAJAS...USAR UN MARCO O NO  EN LA VENTANA DE EDICION ?
                    If usarmarco<>usarmarcoOld  Then
                         reiniciar=1
                         cairo_destroy(cm)
                         cairo_surface_destroy( surf2 )
                         cairo_destroy(c)
                         cairo_surface_destroy( surface )
                         ''''    FT_Done_Face( ftface )
                         
                         Sleep 1
                         Exit Sub
                    End If
                    If (mouseX > 0) And (mouseX <= 20 ) And usarmarco=0 Then ' <=== RESIZE
                         If MouseButtons And 1 Then
                              If s4 = 0 Then
                                   resize = TRUE : s4 = 1
                                   
                                   Exit Do
                              Else
                                   resize = FALSE: s4 = 0
                                   Exit Do
                              End If
                         End If
                         Exit Do  ' OK
                    End If
               End If
               ' 12-07-2021 mousex > 70
               If  s5= 0 And mouseX > 450 And mousex < (ANCHO -70 - mxold) And  usarmarco=0 and mousey < 50 Then
                    Sleep 5 '12-06-2022 15-03-2025 decia 20
                    If  play=NO And playb=NO Then ' durante un play funciona mal esto => se bloquea su uso por ahora
                         x1=mouseX: y1=mouseY
                    End If
                    s5=1  ' tiempo intermedio de cpu???
                    Exit Do
               End If
               ' =========> MOVER VENTANA DRAGAR LA CINTA SUPERIOR con el mouse
               ' And menuNro= 1  '''348  (2* ANCHO/3)
               If MouseButtons And 1 And S5=1 And mouseX > 450  And mousex < (ANCHO -70 - mxold) And  usarmarco = 0 AND mousey < 50 Then
                    Sleep 5  '12-06-2022 15-03-2025 decia 20
                    If  play=NO And playb=NO Then ' durante un play funciona mal esto => se bloquea su uso por ahora
                         x2=mouseX
                         y2=mouseY
                         x0=x0+x2-x1
                         y0=y0+y2-y1
                         
                         ScreenControl SET_WINDOW_POS, x0, y0
                    End If
                    ' mientras mantengo presiondo el mouse pudo mover el mouse con la ventana
                    ' la performance no es tan buena pero funciona
                    
                    Exit Do
                    
               Else
                    s5=0 'mas tiempo de cpu
                    '   Print #1,"sleep s5 3867 ",timer
                    
                    
               End If
               ''https://docs.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-movewindow
               '----------------------------------------------------------------------------------
               '                           <====== [BOTONES] =======>
               '----------------------------------------------------------------------------------
               ' 07-08-2021 lugar para test tamaño 10x8
               ' salir de roll music  unificar jmg 02-03-2024
               If (mousex>=(ANCHO-40-mxold)) And (mousey <= 16)  Then 'LA X DE LA VENTANA GRAFICA
                    If  MouseButtons And 1  Then
                         ''ACA LOGRAMOS CERRAR LA PANTALLA DE ROLL GRAFICO!!!
                         '' SIN ERMINAR EL PROGRAMA screen 0 ES LO QUE HACE POSIBLE ESTO
                         '' NO DESTRUIR NADA Y SEPUEDE VOLVER A USAR
                         '' CERRAMOS EL GRAFICO, PERO EL GRAFICO ES UNICO,,,,
                         
                         Dim As Integer i3
                         If play=SI Or playb=SI Or Cplay=SI Or playEj=SI Then
                              'MessBox( "","Detenga el play primero ")
                              'SetForegroundWindow(hwnd)
                              '  Terminar=2
                              '  Exit Do
                              PARAR_PLAY_MANUAL=SI
                              PARAR_PLAY_EJEC=SI
                              playloop=NO:playloop2=NO
                              
                         End If
                         If ubirtk > 0 or ubiroll > 0 Then ' valen 2
                              Print #1," termina Roll tambien pues es un grafico independiente"
                              salir()
                              Kill ROLLDIR+"procesos.txt"
                              Close
                              End 0
                              ''Exit Do
                         End If
                         
                         FILEFLUSH(-1)
                         
                         If MessageBox(hWnd,"¿CERRAR GRAFICO ? " ,param.titulo ,4 Or 64) =6  Then
                              eventM=eventrbdown ' por si selecciono algo en lista pistas y quedo el loop de menu popup
                              ''''terminar=3
                  abrirRoll= 4 
                  terminar=NO_TERMINAR_CON_DATOS_CARGADOS
                              If teclado=1 Then
                                   cancel_callback(midiin(pmTk(ntk).portin ))
                                   Dim k1 As Integer
                                   k1=pmTk(ntk).portout
                                   alloff( pmTk(ntk).canalsalida,k1 )
                                   listoutAbierto(k1)=0
                                   close_port midiout(k1)
                                   out_free(midiout(k1))
                              End If
                         If MaxPos > 2 Then
                              abrirRoll=REABRIR_ROLL_CON_DATOS_CARGADOS
                              Terminar=NO_TERMINAR_CON_DATOS_CARGADOS
                         Else
                              abrirRoll=NO_CARGAR
                              reiniciar=1
                         End If
                              
                              FileFlush (-1)
                              Screen 0 ''', , ,  GFX_SCREEN_EXIT '''&h80000000
                              If Maxpos > 2 Then
                                   
                                   Terminar=NO_TERMINAR_CON_DATOS_CARGADOS '3  para que no barra la pantalla
                                   abrirRoll=REABRIR_ROLL_CON_DATOS_CARGADOS 'con 4 puede reabrir la ventana con los datos cargados
                                   
                              Else
                                   abrirRoll=NO_CARGAR
                                   reiniciar=1
                              End If
                              
                              Exit Sub
                              
                         Else
                              Terminar=NO_TERMINAR_BARRE_PANTALLA
                              Exit Do ' 06-05-2024
                         End If
                         
                    End If
               End If
               
               ' ======> F7  BOTON -
               If (mousex>=(ANCHO-40-mxold)) And (mousey > 17) And (mousey < 32) Then
                    If  MouseButtons And 1 Then
                         ''      If COMEDIT = FALSE Then
                         ' MOVE VENTANA
                         h=ALTO
                         ScreenControl GET_WINDOW_POS, x0, y0
                         ALTO = ALTO - inc_Penta
                         If ALTO <= ALTO * 0.3 Then
                              ALTO =  ALTO * 0.3
                         End If
                         '    ScreenControl(fb.GET_WINDOW_HANDLE,IhWnd)
                         '    Dim As hWnd hwnd = Cast(hwnd,IhWnd)
                         MoveWindow( hWnd , X0 , (Y0+h-ALTO)\2, ANCHO - mxold,ALTO, TRUE )
                         
                    End If
                    Exit Do
                    
                    ''  EndIf
               End If
               ' BOTON + F8
               If (mousex>=(ANCHO-40-mxold)) And (mousey > 33) And (mousey < 50) Then
                    If  MouseButtons And 1 Then
                         ''    If COMEDIT = FALSE Then
                         ' MOVE VENTANA
                         Dim As Integer w,h
                         h=ALTO
                         ALTO = ALTO + inc_Penta
                         If ALTO >= altoInicial - 1  Then
                              ALTO = altoInicial  - 1
                         End If
                         MoveWindow( hWnd , X0, (Y0+ALTO-h)\2, ANCHO - mxold,ALTO, TRUE )
                         
                    End If
                    Exit Do ' ACA ESTA BIEN QUE NO PROCESE LO QUE SIGUE
                    
                    ''  EndIf
               End If
               
               
               
               If  mouseY > 50 Then '<=== delimitacion de area de trabajo
                    
                    s5=2  ' me nos tiempo de cpu 15-03-2024
                    
                    '''Sleep  1  ' reemplazamos el de S5=2 de antes eso daba 1 mseg de retardo veremos si sirve aca
                    If s3 = 2 Then  ''06-12-2021 jmg
                         s3=0
                    End If
                    '  If CANCIONCARGADA Then 12-02-2022 quedaba en edicion siempre
                    '     S3=0
                    '  EndIf
                    ''s3 = 2 ''20-01-2021 ' otro estado mas?
                    ' <==== MENU CONTEXTUAL INSERCION DE ACORDES CON CTRL+ CLICK DERECHO EN LECTURA ================>
                    ' 2 casos
                    ' 1) en la posicion elegida ya existe una nota de una melodia o secuencia
                    ' 2) no hay nada. En el 1er caso se tomara por omision a la nota como la tónica
                    ' y se armara un acorde con la misma duración a la nota elegida...
                    ' en el caso 2) se necitara 1ero la entrada de una duracióN o tomar la que ya estaba cargada
                    ' en cuyo caso se arma igual que antes el acorde con las selecciones del siguiente menu.
                    ' usaremos la denominacion 1,3,5,7,9 ..4,6..11 etc para las posiciones de las notas del acorde.
                    ' todo se armara segun la escala elegida previamente...el cual pasmos a desarrollar...16-12-2021
                    
                    If COMEDIT=LECTURA Then
                         
                         copiar=0
     '////////////////////// MENU ACORDES ////////////////////////////////                         
                         ' para ingreser automatico acordes a partir de una TONICA futuro--01-12-2021
                         ' ---------- INGRESO ACORDES SIN EDICION CON MENU DE MOUSE
                         If MultiKey(SC_CONTROL) And MouseButtons And 2 And estoyEnOctava < 90 Then 'yyy
    '////////////////////// MENU ACORDES ////////////////////////////////
                             
                              Print #1,"entro al menu acordes"
                              
                              
                              pasoZona1=0:pasoZona2=0
                              Dim As HMENU hpopup1, cancelar,notas3,notas4,notas5,Noinversion,inversion1, inversion2,May6,Sus2
                              Dim As HMENU Mayor,Menor,Dis,Mayor7,Menor7,Dom7,Dis7,Mayor9,Menor9,Dis9, notabase,Aum,Menor7b5,Dom75a
                              Dim As HMENU bVII,bVIIMaj7
                              Dim As Integer event,Posx,Posy
                              ScreenControl GET_WINDOW_POS, x0, y0
                              ' Print #1,"x0 ,y0 en menu contextual " ,x0,y0
                              ' Print #1,"mousex ,mousey en menu contextual ", mousex,mousey
                              ' Print #1,"Posx ,Posy en menu contextual ", Posx ,Posy
                              ' Print #1,"ANCHO ,ALTO en menu contextual ", ANCHO ,ALTO
                              ' Print #1,"mxold, myold ", mxold,myold
                              ' Print #1,"nmxold, nmyold ", nmxold,nmyold
                              '
                              ' You'd have to get the thread id of the graphics window (GetWindowThreadProcessId),
                              ' set a WH_GETMESSAGE hook with that thread id and then process the command messages
                              ' in your hook function. chino basico je                                                                  'WS_THICKFRAME
                              Dim As hwnd haco
                              Posx=mousex
                              Posy=mousey
                              MousexNotaElegida=Posx
                              PianoNotaElegida=PianoNota
                              'Print #1, "mousex nota original ";mousex
                              'Print #1, "PianoNota original ";PianoNota
                              'Print #1, "nsE otiginal "; nsE
                              ' determinacion de la posicion y duracion en el click del mouse...igual que en Sc_Z
                              Print #1,"gap1 deberia ser 9 ", gap1
                              indicePos=(mousex-gap1)/anchofig + posishow
                              'Print #1,"indicePos original ",indicePos
                              
                              ''''estoyEnOctava = *po '17-07-2025
                              '' en lectura anda PianoNota
                              estoyEnOctava  =1 + (PianoNota -12 + nsE)/13
                              Print #1,"ACORDES: indicePos,estoyEnOctava ",indicePos ,estoyEnOctava
                              ' dur anterior en vector a modificar
                              'si se da click sobre una nota hay que buiscar su comienzo
                              curpos=(mousex -gap1)/anchofig '''19-07-2025
                              '' curpos=indicePos - posishow
                              Print #1, "1 curpos o Col "; curpos
                              notacur=nsE
                              nsEelegida=nsE
                              Print #1,"notacur "; notacur
                              
                              resultado= BuscarNota (1,curpos, nsEelegida,0)
                              notacur=CUByte(nSEelegida)
                              If resultado = 1 Then
                                   Print #1,"BuscarNota sin resultados curpos notacur ",curpos,notacur
                              Else
                                   indicePos=curpos + posishow
                                   Print #1, "(I)indicePos, notacur, curpos,posishow ",indicePos, notacur,curpos, posishow
                                   Print #1,"encontro onoff 2 " ,Roll.trk(indicePos, PianoNota+SumarnR(PianoNota)).onoff
                                   
                              End If
                              
                              '---------------------------------------------
                              Rolldur = CInt(Roll.trk(indicePos,(12-nsE +(estoyEnOctava -1) * 13)).dur)
                              Rollnota= CInt(Roll.trk(indicePos,(12-nsE +(estoyEnOctava -1) * 13)).nota)
                              
                              If Rollnota = 0 Or Rollnota=181 Or Rolldur=0 or Rolldur=181 Then ' construimos acorde donde no haya nada
                                   Rollnota = nsE
                                   Rolldur = DUR
                                   Vaciodur= TRUE
                              End If
                              If DUR <> Rolldur And DUR > 0  Then
                                   Vaciodur= TRUE ' cambio la duracion se necesita un RecalCompas
                                   Rolldur=DUR
                              End If
                              If DUR=0 And RollDur > 0 Then
                                   DUR=RollDur
                              End If
                              If DUR=0 And RollDur = 0 Then
                                   Exit Do
                              End If
                              
                              
                              
                              '''' DUR=0
                              '   Print #1,"ACORDES: Rolldur ",Rolldur
                              '   Print #1,"ACORDES: nsE ",nsE
                              '   Print #1,"ACORDES: nR ",nR
                              '   Print #1,"ACORDES: PianoNota del piano ",PianoNota
                              '   Print #1,"ACORDES: vovlemos a nR  ",PianoNota + SumarnR(PianoNota)
                              ' nsE,nR y PianoNota se calculan en creaPenta..solo depende de mousey
                              ' aunque de click derecho no importa el mouse y no depende del click
                              ' PianoNota=(12-nsE +(estoyEnOctava -1) * 13) ' es nR ya lo tengo
                              ' indice de la nota en el vector = nR,vertical como NA NB
                              ' determinacion de la notapiano...
                              ' calcualdo en CreaPenta -> PianoNota= nR - restar (nR) esto para el teclado real pero en roll es nR
                              ' trabajo con Pianonota y luego convietrto a nR de nuevo...,con Pianonota
                              ' para reconvertir volver debo usar SumaNr
                              '---------------------------------------------------
                              ' PARA GRABAR el acorde en Roll necesito guadar nsE (nota) ,el nro octava,
                              ' y acordeNro son 3 numeros...con ellos recosntruyo el acorde y lo escribo arriba
                              ' en la octava y en la posicion gurdada ej CMayor, Dm7, G7 etc
                              
                              
                              ' haco = OpenWindow("Acordes", x0+Posx ,y0+Posy,40,40,WS_VISIBLE Or WS_THICKFRAME , WS_EX_TOPMOST ) 'Or WS_EX_TRANSPARENT  )
                              ' VALOR POR OMISION  NOTA ORIGEN O DE COMIENZO -> 1 tonica
                              
                              ' --------------- 24-01-2022 VOY A GRABAR EL ACORDE EN ROLL PARA MOSTRAR SU NOMBRE
                              ' ARRIBA DE LA OCTAVA DONDE SE USA ..CON UN FONT MAS CHICO TAL VEZ ,,,,
                              ' VARIABLE NUEVA acordeNro tipo integer shared
                              ' la existencia de un acorde la ponemos en .inst con el nro 201 (solo indica buscar acorde)
                              ' de una octava en ocurrencia 12 como las escalas me indica que hay un acorde
                              ' o sea pueden subsistir la informacion de un acorde y una escala 77777
                              ' el resto de la informacion del acorde son nsE y acordeNro la poneos en la octava
                              ' que no se usa la mas alta que sera diferente segun el tamaño de octavas elegido
                              ' que será la octava hasta+1 ahi tenemos 12 posiciones verticales sin usar
                              ' usamos la correspondiente al nro de octava contando como nsE nsE=1 octava 1
                              ' hasta nsE=8 tenemos 8 octavas..
                              ' CALCULO DE SITIO DONDE GUARDO LA INFO DE ACORDE, EL RANGO ES
                              ' COMIENZO 11 + (hasta-2)*13+1   FINAL 11+ (hasta -1)*13
                              ' la octava actual es=estoyEnoctava y debo encontrar en que sitio lo grabare.
                              ' la octava inferior 'desde' va siemrpe en el 1er lugar libre en el caso de maximo
                              ' en 103, en default el 1ero seria 90. de ahi en masa sumo la cantidad de octavas
                              ' de 1 a 9 son 9-1 =8 (0,1,2,3,4,5,6,7), de 4 a 8 son 8-4=4 (3,4,5,6)
                              ' 'estoyEnOctva' me da el nro de octava respecto al maximo (0,1,2,3,4,5,6,7)
                              ' en el caso de default dira la 1er octava es 4 pues comienza desde 0 se vera
                              ' en el grafico la octava 3 la 1era que es al 4 del rango total empezando de
                              ' la octava 0.Luego el lugar se cuenta desde la octava 'desde' en adelante
                              ' nR=desde
                              ' calculo nR con nsE=0 inicial en default = 12-nsE+ (estoyEnOctava -1)*13 =12+39=51
                              ' nR=51, indice de roll donde pongo la info d ela existencia de acorde en esa octava
                              ' ocatva 4 default, es la 3 de la capacidad total. Si quiero poner en la siguietne octava
                              ' 12 + 4*13=12+52=64
                              ' lugares nR-> 12-24-36-48-60-72-84 en Notapiano seria
                              ' o sea NB=0 to NA=115  step 12 salta 12 o sea cae en la 13 que es 12 ya que
                              ' Na empieza en 0,(0,1,2,3,4,5,6,7,8,9,10,11) son 12 la proxima es 12 y hubo
                              ' un salto de 12 y es al 13 si cuento desde 1 en vez de 0
                              ' la ocatava siguietne empieza en 12 +13=25
                              ' 0,12,25,38,51,64,77,90,103, como vemos salta en 12
                              ' LA NOTA SELECCIONADA SERA UNA TONICA, 3ERA,5TA, 6,7,9,11 ETC
                              'Print #1,"indicePos original ",indicePos
                              
                              Dim As HWND hwndOpc
                              hwndOpc=OpenWindow("",Posx,Posy-100,200,240,WS_OVERLAPPEDWINDOW Or WS_VISIBLE)
                              '' faltaria en un futuro ver acordes cerrados y abertos pero eso es mas un trabajo del
                              ' usuario podran mover las notas del acorde formado , verificar el movimiento de
                              ' notas individuales ,, MOVER UNA TRASPOSICION SEMITONO A SEMITONO HASTA LLEGAR A SU POSICION
                              ' UNA OCTAVA MAS ARRIBA O MAS ABAJO, LA TECNICA PODRIA SER ESA PONER UNA OPCION DE SUBIR O BAJAR
                              ' UNA OCTAVA CADA NOTA SELECCIONADA INDIVIDUALMENTE,
                              
                              Dim As Integer res=0,i1, evento, salidaTotal=0
                              Dim As Double  inicio, retardo
                              
                              TextGadget  (0,10,10,180,30, "LA NOTA ELEGIDA ES..",SS_CENTER)
                              
                              CheckBoxGadget( 1,10 ,  40, 90, 20, "Tonica")',, hwndOpc)
                              CheckBoxGadget( 2,10 ,  60, 90, 20, "3era")',, hwndOpc)
                              CheckBoxGadget( 3,10 ,  80, 90, 20, "4ta")',, hwndOpc) 'sus
                              CheckBoxGadget( 4,10 , 100, 90, 20, "5ta")',, hwndOpc)
                              CheckBoxGadget( 5,10 , 120, 90, 20, "6ta")',, hwndOpc)
                              CheckBoxGadget( 6,10 , 140, 90, 20, "7ma")',, hwndOpc)
                              CheckBoxGadget( 7,10 , 160, 90, 20, "9na")',, hwndOpc)
                              ' EN UNA MELODIA GENERALMENTE SUS NOTAS SON SIEMPRE LA NOTA MAS ALTA DE UN ACORDE
                              ' ERGO SE SUELE USAR LA 1ER INVERSION COMUNMENTE DONDE LA FUNDAMENTAL PASA AL TOPE.
                              ' PERO ACA GENERAMOS MAS POSIBILIDADES QUE LA NOTA DE LA SECUENCIA SEA UNA 3ERA 57A 4TA,7MA 9NA
                              inicio=Timer
                              Do
                                   evento=WaitEvent()
                                   
                                   If evento= eventclose  Then
                                        Close_Window(hwndOpc)
                                        salidaTotal=1
                                        Exit Do
                                   End If
                                   If evento=eventgadget Then
                                        For i1=1 To 7
                                             If   EventNumber()=i1 Then
                                                  Print #1,"seleccion de Funcion ", i1
                                                  res=i1
                                                  Exit For
                                             End If
                                             
                                        Next i1
                                        
                                        If i1 > 0 Then
                                             Close_Window(hwndOpc)
                                             Exit Do
                                        End If
                                        
                                   End If
                                   retardo=Timer
                                   If retardo-inicio > 10 Then ' le damos 10 segundos para decidir y/o mover la ventanita
                                        Close_Window(hwndOpc)
                                        salidaTotal=1
                                        Exit Do
                                        
                                   End If
                              Loop
                              If salidaTotal=1 Then
                                   Exit Do
                              Else
                                   salidaTotal=0
                              End If
                              
                              'Print #1,"seleccionado res "; res
                              'Print #1, "nsEelegida "; nsEelegida
                              'Print #1,"1 MousexNotaElegida"; MousexNotaElegida
                              'Print #1, "PianoNotaElegida "; PianoNotaElegida
                              
                              '----------------
                              ''Print #1,"1 ) maxpos antes de ventana acordes ", MaxPos
                              
                              haco = OpenWindow("",Posx ,Posy,anchofig*20,60,WS_VISIBLE Or WS_THICKFRAME  , WS_EX_TOPMOST Or WS_EX_TOOLWINDOW )''Or WS_EX_TRANSPARENT  )
                              UpdateInfoXserver()
                              WindowStartDraw(haco)
                              fillrectdraw(6,6,&hffffff) '  ERA 2,2 CON TICKS PASAMOS A 5 MNIMO TAMAÑO
                              TextDraw(6,6,"[X]",&hffffff)
                              StopDraw
                              hpopup1 =CreatePopMenu()
                              
                              
                              notas3   =OpenSubMenu(hpopup1," Acorde 3 Notas") 'triadas
                              notas4   =OpenSubMenu(hpopup1," Acorde 4 Notas") ' septimas
                              notas5   =OpenSubMenu(hpopup1," Acorde 5 Notas") ' novenas ...once 13 COMPLETAS
                              notabase =OpenSubMenu(hpopup1," Esta Nota Base es ...") ' si la nota elegida será Tonica 3era 5ta etc
                              cancelar =OpenSubMenu(hpopup1,"<-Cancelar->")
                              
                              ' 3 NOTAS -------------------------------->
                              Mayor=OpenSubMenu(notas3,"Mayor, ")
                              Menor=OpenSubMenu(notas3,"Menor, m")
                              Dis  =OpenSubMenu(notas3,"Dis, º")
                              Aum  =OpenSubMenu(notas3,"Aum, +")
                              Sus2 =OpenSubMenu(notas3,"Sus2  ")
                              bVII =OpenSubMenu(notas3,"bVII = Mayor bajar base 1 semitono ")
                              ' 4 NOTAS -------------------------------->
                              Mayor7   =OpenSubMenu(notas4,"May7")
                              Menor7   =OpenSubMenu(notas4,"Menor7, m7,-7")
                              Menor7b5 =OpenSubMenu(notas4,"Menor7b5, m7(b5),-7(b5)")
                              Dom7     =OpenSubMenu(notas4,"Dominante 7, 7")
                              Dom75a   =OpenSubMenu(notas4,"Dominante +7, 7#5, 7+5")
                              Dis7     =OpenSubMenu(notas4,"Dis 7,o º7")
                              May6     =OpenSubMenu(notas4,"May 6,o (6)")
                              '
                              '5 NOTAS --------------------------------->
                              Mayor9=OpenSubMenu(notas5,"Mayor 9, 9")
                              Menor9=OpenSubMenu(notas5,"Menor 9, -9")
                              Dis9  =OpenSubMenu(notas5,"Dis 9, º9")
                              
                              ' Deberia hacer un algoritmico para evitar tanto desarrollo de posibilidades?, datos que tengo para el algoritmo
                              ' la nota elegida, si es mayor menor etc, si es acorde base, o 1era inv o 2da inv,,
                              
                              MenuItem (1001,Mayor,"No inv")       'triada -> 7 CASOS TONICA, 3ERA,4TA,5TA,67A, 7MA,9NA LISTO
                              Menuitem (1002,Mayor,"1era inv o 6") 'triada -> 7 CASOS TONICA, 3ERA,4TA,5TA,67A, 7MA,9NA LISTO
                              Menuitem (1003,Mayor,"2da inv")  ' triada
                              
                              MenuItem (1004,Menor,"No inv")  ' triada
                              Menuitem (1005,Menor,"1era inv o 6")  ' triada
                              Menuitem (1006,Menor,"2da inv")  ' triada
                              
                              MenuItem (1007,Dis,"No inv")  ' triada
                              Menuitem (1008,Dis,"1era inv o 6")  ' triada
                              Menuitem (1009,Dis,"2da inv")  ' triada
                              
                              MenuItem (1010,Aum,"No inv")  ' triada
                              Menuitem (1011,Aum,"1era inv o 6")  ' triada
                              Menuitem (1012,Aum,"2da inv")  ' triada
                              
                              
                              ' ------------------------------------------------------
                              MenuItem (1013,Mayor7,"No inv ")
                              Menuitem (1014,Mayor7,"1era inv o 6")
                              Menuitem (1015,Mayor7,"2da inv")
                              Menuitem (1016,Mayor7,"3era inv")
                              
                              MenuItem (1017,Menor7,"No inv ")
                              Menuitem (1018,Menor7,"1era inv o 6")
                              Menuitem (1019,Menor7,"2da inv")
                              Menuitem (1020,Menor7,"3era inv")
                              
                              MenuItem (1021,Menor7b5,"No inv ")
                              Menuitem (1022,Menor7b5,"1era inv o 6")
                              Menuitem (1023,Menor7b5,"2da inv")
                              Menuitem (1024,Menor7b5,"3era inv")
                              
                              MenuItem (1025,Dom7,"No inv")   ' domianante 7 o M7
                              Menuitem (1026,Dom7,"1era inv o 6")
                              Menuitem (1027,Dom7,"2da inv")
                              Menuitem (1028,Dom7,"3era inv")
                              
                              MenuItem (1029,Dom75a,"No inv")   ' domianante 7 5 aumentda
                              Menuitem (1030,Dom75a,"1era inv o 6")
                              Menuitem (1031,Dom75a,"2da inv")
                              Menuitem (1032,Dom75a,"3era inv")
                              
                              MenuItem (1033,Dis7,"No inv") ' disminuida
                              Menuitem (1034,Dis7,"1era inv o 6")
                              Menuitem (1035,Dis7,"2da inv")
                              Menuitem (1036,Dis7,"3era inv")
                              
                              MenuItem (1037,May6,"No inv   6") ' Mayor 6ta
                              Menuitem (1038,May6,"1era inv o 6/3ERA")
                              Menuitem (1039,May6,"2da inv  6/5ta" )
                              Menuitem (1040,May6,"3era inv 6/6ta ") ' C6/A =Am7
                              '----sus2 triada
                              MenuItem (1041,Sus2,"No inv")  ' triada
                              Menuitem (1042,Sus2,"1era inv o 6")  ' triada
                              Menuitem (1043,Sus2,"2da inv")  ' triada
                              ' ---fin sus2 triada
                              '---bVII triada y cuatriada
                              MenuItem (1044,bVII,"1era inv o 6")  ' triada
                              Menuitem (1045,bVIIMaj7,"1era inv o 6")  ' cuatriada
                              '     Menuitem (1046,bVII,"2da inv")  ' triada
                              
                              ' .--fin bVII
                              '--------------------------------------------------
                              '    MenuItem (1037,Mayor9,"No inv")
                              '    Menuitem (1038,Mayor9,"1era inv o 6")
                              '    Menuitem (1039,Mayor9,"2da inv")
                              
                              '    MenuItem (1040,Menor9,"No inv")
                              '    Menuitem (1041,Menor9,"1era inv o 6")
                              '    Menuitem (1042,Menor9,"2da inv")
                              
                              '     MenuItem (1043,Dis9,"No inv")
                              '    Menuitem (1044,Dis9,"1era inv o 6")
                              '    Menuitem (1045,Dis9,"2da inv")
                              
                              '    MenuItem (1046,notabase,"Es Tonica")
                              ' aca puedo decir que la base tonica es la nota del click, Notapiano
                              ' nuevo campp  1,2,3,4,5,6,7.8.9.10,11,12
                              
                              Menuitem (1047,notabase,"Es 3era ")
                              
                              Menuitem (1048,notabase,"Es 5ta ")
                              
                              Menuitem (1049,notabase,"Es 7ma ")
                              
                              ' es 4ta, 6ta, 9na, 11a  ¿? podriamo agregar
                              Menuitem (1050,notabase,"Es 4ta o 11")
                              
                              Menuitem (1051,notabase,"Es 6ta ")
                              
                              Menuitem (1052,notabase,"Es 9ma ")
                              
                              Menuitem (1053,notabase,"Es 11va o 4ta")
                              
                              
                              MenuItem(1100,cancelar,"Salir")
                              
                              DisplayPopupMenu(hpopup1, GlobalMouseX,GlobalMouseY)
                              
                              ' mouse _event win32,,,
                              
                              Print #1,"indicePos por aca  ",indicePos
                              Print #1,"2 MousexNotaElegida"; MousexNotaElegida
                              Do
                                   event=WaitEvent
                                   If event=eventclose Then
                                        Delete_Menu (hpopup1)
                                        Close_Window(hpopup1)
                                        Close_Window(haco)
                                        
                                        Exit Do
                                   End If
                                   If WM_VKEYTOITEM And  EventKEY = VK_ESCAPE Then
                                        Delete_Menu (hpopup1)
                                        Close_Window(hpopup1)
                                        Close_Window(haco)
                                        
                                        Exit Do
                                   End If
                                   'debere buscar un algoritmo distinto para reducir los casos
                                   '1) formacion de escala  por semitonos Ej mayor. T T S T T T S
                                   '2) formacion de acorde mayor triada en base a 1) ´partiendo de nota X
                                   ' x, x+2T, x + 3T +S.,,,o x, x+4s,x+7s,,o
                                   ' x, x1=x+4S, x2=x1+3s, las escalas las tengo, se debe definir cada
                                   ' tipo de acorde segun su escala luego con dos variables escala y nota
                                   ' saco el acorde en esa escala. Si no uso escala defino el acorde por su
                                   'definicion que es lo que hago aca y por su posicion en el acorde
                                   ' en general se acepta que la nota en una melodia es la mas aguda del acorde
                                   'generado y asi se armó los casos. luego si se desea que la nota no sea
                                   'nesesaraiamente la mas aguda aparecen muchos casos mas!!! intento hacerlos
                                   ' pero no se si tiene sentido. Se deberia usar LA 1ERA INVERSION EN TODOS
                                   ' LOS TIPOS DE ACORDES DONDE LA NOTA QUE SERIA SIEMPRE LA FUNDAMENTAL
                                   ' PARA A SER LA NOTA MAS AGUDA EJ C-E-G EN 1era inversion E-G-C y asi
                                   'la nota de la melodia siemrpe es la mas aguda, esto pretende que el
                                   'acompañamiento o armonia esta siempre en tonos mas bajos, que tampoco
                                   ' es verdad pero vale para un solo de instrumento que quiera sentirse
                                   ' como melodia su nota mas aguda.Aunque porque no hacer que la melodia
                                   ' sea la nota mas baja , esos dos casos son mas faciles para que el oido
                                   ' siga y construya una melodia reconociendo lo mas agudo o lo mas bajo
                                   ' en tonos medios creo que se dificultaria seguir una melodia , en el caso
                                   ' de que la nota sea la mas grave es el acorde SIN INVERTIR.
                                   'Luego la armonisacion basica podria ser con un acorde sin invertir
                                   ' o en 1era inversion, en un mix voz + instrumento podriamos tener
                                   ' C E G C el ultimo C la voz armaria una 1era inversion y el instrumento
                                   ' C E G un acorde fundamental o E G C + C EL SEGUNDO C una octava mas arriba
                                   ' la vos y todo seria 1era inversion.
                                   ' con segunda inversion seria instrumento--> G-C-E <-.+ 1octava.->E <---voz
                                   'ahi la voz mas aguda es la 3era de un acorde en 2da inverion o
                                   ' instrumento--> G-C-E <-.+ 1octava.->G <---voz , tendiramos a la voz
                                   ' en una 5ta del acorde en su segunda inversion, o sea el uso de los casos
                                   ' que siguen puede ser necesario agragar otra nota segun el tipo de acorde
                                   ' ejemplo mi nota es el G quiero usar la 2da inversion pero ademas que sea
                                   ' la mas aguda , entonces agrego un C inferior y a ese C le armo la 2da inversion
                                   ' entonces debo preguntar es la nota es la quinta de una segunda inversion
                                   ' pero ademas es la mas aguda y para ello debo agregar el C mencionado inferior
                                   ' si no la nota pasaria ser la 5ta y la nota mas grave
                                   ' en una CUATRIADA la nota mas aguda es con la 1er inversion
                                   ' LA IDEA SERIA ALMACENAR EL NRO DE ACORDE O ANALIZARLO PARA SABER CUAL ES
                                   ' EN UNA INSPECCION PARA ELLOS SE CREO LA VARIABLE acordeNro habria
                                   ' que almacenarlo en la secuencia en el ONOFF=2 POR EJEMPLO TOMAR UN CAMPO
                                   ' Y PONERLE EL NRO DE ACORDE A LA NOTA ORIGEN DEL ACORDE Y PARA ELLO
                                   ' DETECTADO EL ONOFF2 TOMAR ESE NRO DE ACORDE Y EN UNA TABLITA TRAER
                                   ' AL USUARIO EL NOMBRE DEL ACORDE EJ
                                   If event=EventMenu then
                                        Select case EventNumber
                                             ' TRIADAS
                                        Case 1001
                                             'NO INVERSION Mayor   C-> E-> G ok  apilando hacia arriba desde C, C es la nota mas baja
                                             'Print #1,"3 MousexNotaElegida"; MousexNotaElegida
                                             acordeNro=1
                                             Select Case res '''ACORDES MAYORES TRIADAS SIN INVERTIR  terminado
                                             Case 1  ' la nota es la tonica
                                                  armarAcorde(res ,4, 7, 0) ' [C]->E->G mayor 4, 7 ,  (3era, 5ta,0) hacia arriba
                                             Case 2  ' es la 3era y no invertida
                                                  armarAcorde(res ,-4, 3, 0) ' C <- [E] -> G mayor -4, 3 ,
                                             Case 3 '  es la 4ta sus4 suspendida remplaza la 3era y no invertida
                                                  armarAcorde(res , -5, 2, 0) '  C <- [F] <- G mayor -5, 2 ,
                                             Case 4 '  es la 5ta y no invertida
                                                  armarAcorde(res , -3, -7, 0) ' C <- E <- [G] mayor -4, 3 ,  DE QUINTA BAJO A 3ERA Y LUEGO TONICA
                                             Case 5 '  es la 6ta del acorde mayor
                                                  armarAcorde(res , -5, -9, 0) ' C<-E<-[A]  DE 6TA BAJO A 3ERA Y LUEGO TONICA
                                             Case 6  ' es la 7ma
                                                  armarAcorde(res , -7, -11, 0) ' C<-E<-[B] ' DE 7MA BAJO A 3ERA Y LUEGO TONICA
                                             Case 7  ' ES LA   NOVENA 9NA
                                                  armarAcorde(res , -10, -14, 0) ' C<-E<-[D] ' DE 9NA BAJO A 3ERA Y LUEGO TONIA
                                             End Select
                                             
                                             'Print #1,"2 ) maxpos despues case 1001 de ventana acordes ", Maxpos
                                             
                                        Case 1002   '''ACORDES MAYORES 1ERA INVERSION
                                             acordeNro=2
                                             Select Case res
                                             Case 1 ' la nota es la tonica  E G [C] ok  C es la mas aguda tonica en este
                                                  'caso y para abajo viene 1ero la 5ta y luego la 3era
                                                  armarAcorde(res ,-8, -5, 0) '' hacia abajo podria poner 3era -8, 5ta -5, 0
                                             Case 2 ' la nota es la 3era en una invertida  [E] G C ok  E es la mas grave en este caso y
                                                  'para arriba vienen 1ero la 5ta y luego la tonica
                                                  armarAcorde(res ,3, 8, 0) '' hacia abajo podria poner 3era -8, 5ta -5, 0
                                             Case 3 ' la nota es la 4ta en una invertida  [F] G C ok  F la 4ta es la mas grave en este
                                                  'caso y para arriba vienen 1ero la 5ta y luego la tonica
                                                  armarAcorde(res ,7, 2, 0) '' hacia arriba podria poner tonica  7, 5ta 2, 0
                                             Case 4 ' la nota es la 5ta  de una mayor invertida  E<- [G]-> C ok , G es la 5ta esta en el medio
                                                  'para arriba viene 1ero la tonica y para abajo la tercera se pasa 3era, tonica,0
                                                  armarAcorde(res ,-3, 5, 0)
                                             Case 5 '  es la 6ta del acorde mayor invertida E [A] C
                                                  armarAcorde(res , -5, 3, 0) ' E<-[A]->C   3ERA -5 Y LUEGO TONICA +3
                                             Case 6  ' es la 7ma en un acorde mayor invertido , latonica la mas aguda el C
                                                  armarAcorde(res , -7, 1, 0) ' E<-[B]->C ' DE 7MA BAJO A 3ERA -7, Y LUEGO subo a TONICA +1
                                                  
                                             Case 7  ' ES LA   NOVENA 9NA de un mayor invertido
                                                  armarAcorde(res , -10, 10, 0) ' E<-[D]->C ' DE 9NA BAJO A 3ERA Y LUEGO TONIA , acorde muy abierto
                                                  
                                             End Select
                                             
                                             
                                        Case 1003 ' TRIADA SEGUNDA INVERSION listo
                                             ' 2DA INVERSION MAYOR  G C E ok  5ta  -5 <- C -> 4  3era
                                             acordeNro=3
                                             Select Case res
                                             Case 1 ' la nota es la tonica en un  acorde en 2da inversion  G [C]  E ok  C es la del medio en este
                                                  'caso y para abajo viene 1ero la 5ta y luego para arriba la 3era
                                                  armarAcorde(res ,4, -5, 0) '' ESTABA -- listo
                                             Case 2 ' la nota es la 3era en una 2da invertida   G C [E] ok  E es la mas aguda en este caso y
                                                  'para abajo vienen 1ero la 5ta y luego la tonica
                                                  armarAcorde(res ,-9, -4, 0) '' hacia abajo podria poner 3era -8, 5ta -5, 0 listo
                                             Case 3 ' la nota es la 4ta en una 2da invertida   G C [F] ok  F la 4ta es la mas aguda en este
                                                  'caso y para abajo vienen 1ero la 5ta y luego la tonica
                                                  armarAcorde(res ,-5 ,-10, 0) '' hacia abajo podria poner tonica  -5, 5ta -10, 0
                                                  
                                             Case 4 ' la nota es la 5ta  de una mayor 2da invertida   [G]-> C-> E ok , G es la 5ta esta la mas baja
                                                  'para arriba viene 1ero la tonica y luego la tercera
                                                  armarAcorde(res ,9, 5, 0)  '' 9 para llegar a la 3era E. 5  para llegar a la tonica C listo
                                             Case 5 '  es la 6ta del acorde mayor 2da invercion [A] C E
                                                  armarAcorde(res , 3, 7, 0) ' [A]->C->E  TONICA +3, 3era 7
                                             Case 6  ' es la 7ma en un acorde mayor 2da invercion, latonica la mas aguda el C
                                                  armarAcorde(res , 1, 5, 0) ' [B]->C-E ' DE 7MA arriba tonica 1, 3era
                                                  
                                             Case 7  ' ES LA   NOVENA 9NA de un mayor 2da inversion, o sea tomo una 2da inversion y de ella la 9na
                                                  armarAcorde(res , 10,14,0) ' [D]->C->E ' DE 9NA arriba TONICA , y luego 3era acorde muy abierto
                                                  
                                             End Select
                                             
                                             
                                             
                                             ' -----------------
                                        Case 1004 ' Menores <------------No inversion LISTO
                                             acordeNro=4
                                             Select Case res '''ACORDES MENORES SIN INVERTIR listo
                                             Case 1  ' la nota es la tonica
                                                  armarAcorde(res ,3, 7, 0) ' menor 3,7 ..C, Eb, G ok
                                             Case 2  ' es la 3era y no invertida
                                                  armarAcorde(res,-3, 4,0) ' C <- [Eb] -> G menor -3, 4  ok
                                             Case 3 '  es la 4ta sus4 suspendida remplaza la 3era y no invertida 4ta justa 2.5 tonos o 5 semitonos
                                                  armarAcorde(res ,-5 , 2, 0) '  C <- [F] <- G menor -5, 2 , ? Eb-> F seria 4ta
                                                  ' es igual que para mayor es unica tanto para mayor como menor
                                             Case 4 '  es la 5ta y no invertida de una menor
                                                  armarAcorde(res ,-4 ,-7 , 0) ' C <- Eb <- [G] mayor -4, 3 ,  DE QUINTA BAJO A 3ERA Y LUEGO TONICA
                                             Case 5 '  es la 6ta del acorde menor
                                                  armarAcorde(res ,-6 , -9, 0) ' C<-Eb<-[A]  DE 6TA BAJO A 3ERA Y LUEGO TONICA
                                             Case 6  ' es la 7ma de un acorde menor
                                                  armarAcorde(res ,-8 ,-11 , 0) ' C<-Eb<-[B] ' DE 7MA BAJO A 3ERA Y LUEGO TONICA sin la 5ta
                                             Case 7  ' ES LA   NOVENA 9NA de una menor
                                                  armarAcorde(res ,-11 ,-2 , 0) ' C<-Eb<-[D] ' DE 9NA BAJO A 3ERA Y LUEGO TONIA
                                             End Select
                                             
                                             
                                             
                                             '-----------------------------LISTO---------
                                             
                                        Case 1005  ' MENORES 1ERA INVERSION TRIADA
                                             acordeNro=5
                                             Select Case res '''ACORDES MENORES 1era INVERCION    listo
                                             Case 1  ' la nota es la tonica
                                                  armarAcorde(res ,-9, -5, 0) ' Eb, G ,[C]' menor  3,5 1era inversion ok
                                             Case 2  ' es la 3era
                                                  armarAcorde(res,9, 4,0) ' -> [Eb]-> G->C   menor 1 5 ok
                                                  
                                             Case 3 '  es la 4ta sus4 suspendida remplaza la 3era e invertida 4ta justa 2.5 tonos o 5 semitonos
                                                  armarAcorde(res ,7 , 2, 0) '  [F] -> G-> C menor 1 , 5 , ? Eb-> F seria 4ta
                                                  ' es igual que para mayor es unica tanto para mayor como menor
                                             Case 4 '  es la 5ta e invertida de una menor
                                                  armarAcorde(res ,-4 , 5 , 0) ' Eb <- [G]-> C mayor 3, 1  DE QUINTA BAJO A 3ERA Y LUEGO sube a TONICA
                                             Case 5 '  es la 6ta del acorde menor invertido
                                                  armarAcorde(res ,-6 , 3, 0) ' Eb<-[A]->C  DE 6TA BAJO A 3ERA Y LUEGO TONICA
                                             Case 6  ' es la 7ma de un acorde menor invertido
                                                  armarAcorde(res ,-8 ,1 , 0) ' Eb<-[B]->C ' DE 7MA BAJO A 3ERA Y LUEGO TONICA sin la 5ta
                                             Case 7  ' ES LA   NOVENA 9NA de una menor invertida
                                                  armarAcorde(res ,-11 ,10 , 0) ' Eb<-[D]->C ' DE 9NA BAJO A 3ERA Y LUEGO TONIA
                                             End Select
                                             
                                             
                                        Case 1006 ' MENORES 2DA INVERSION TRIADA listo
                                             acordeNro=6
                                             Select Case res '''ACORDES MENORES 2da INVERSION listo
                                             Case 1  ' la nota es la tonica
                                                  armarAcorde(res ,3, -5, 0) ' G ,[C] , Eb' menor 2da inversion ok
                                             Case 2  ' es la 3era
                                                  armarAcorde(res,-3,-8 ,0) ' ->  G<-C<-[Eb]   menor  ok
                                             Case 3 '  es la 4ta sus4 suspendida remplaza la 3era e invertida 4ta justa 2.5 tonos o 5 semitonos
                                                  armarAcorde(res ,-5 , -10, 0) '   -> G<-C<-[F] menor 1 , 5 , ? Eb-> F seria 4ta
                                                  ' es igual que para mayor es unica tanto para mayor como menor
                                             Case 4 '  es la 5ta e invertida de una menor
                                                  armarAcorde(res ,8, 5 , 0) ' [G]-> C->Eb  mayor 3, 1  DE QUINTA Arriba tonica y LUEGO sube a 3era
                                             Case 5 '  es la 6ta del acorde menor invertido
                                                  armarAcorde(res ,6 , 3, 0) ' [A]->C->Eb  DE 6TA sube A tonica  Y LUEGO sube a 3era
                                             Case 6  ' es la 7ma de un acorde menor invertido
                                                  armarAcorde(res , 4 ,1 , 0) ' [B]->C Eb' DE 7MA sube  A tonica Y LUEGO sube  3ERA, SIN 5TA
                                             Case 7  ' ES LA   NOVENA 9NA de una menor invertida
                                                  armarAcorde(res ,13 ,10 , 0) ' [D]->C->Eb' DE 9NA BAJO A 3ERA Y LUEGO TONIA (13 O 1 A Eb)
                                             End Select
                                             
                                             '
                                             ' -----------disminuida
                                        Case 1007
                                             acordeNro=7
                                             Select Case res '''ACORDES DISMINUIDA SIN INVERTIR  LISTO
                                             Case 1  ' la nota es la tonica
                                                  armarAcorde(res ,3, 6, 0) ' disminuida 3,6 C,Eb,Gb
                                             Case 2  ' es la 3era y no invertida
                                                  armarAcorde(res,-3, 3,0) ' C <- [Eb] -> Gb menor -3, 4  ok
                                             Case 3 '  es la 4ta sus4 suspendida remplaza la 3era y no invertida 4ta justa 2.5 tonos o 5 semitonos
                                                  armarAcorde(res ,-5 , 2, 0) '  C <- [F] -> G menor -5, 2 , ? Eb-> F seria 4ta
                                                  ' es igual que para mayor es unica tanto para mayor como menor ydisminuida
                                             Case 4 '  es la 5ta y no invertida de una disminuida
                                                  armarAcorde(res ,-3 ,-6 , 0) ' C <- Eb <- [Gb] mayor -4, 3 ,  DE QUINTA BAJO A 3ERA Y LUEGO TONICA
                                             Case 5 '  es la 6ta del acorde disminuido es la misma en todos
                                                  armarAcorde(res ,-6 , -9, 0) ' C<-Eb<-[A]  DE 6TA BAJO A 3ERA Y LUEGO TONICA
                                             Case 6  ' es la 7ma de un acorde disminuido es igual
                                                  armarAcorde(res ,-8 ,-11 , 0) ' C<-Eb<-[B] ' DE 7MA BAJO A 3ERA Y LUEGO TONICA sin la 5ta
                                             Case 7  ' ES LA   NOVENA 9NA de una disminuida es igual
                                                  armarAcorde(res ,-11 ,-14 , 0) ' C<-Eb<-[D] ' DE 9NA BAJO A 3ERA Y LUEGO TONIA
                                             End Select
                                             
                                             
                                        Case 1008 ' DISMINUIDA 1ERA INVVERSION
                                             acordeNro=8
                                             Select Case res '''ACORDES DISMINUJIDA 1era INVERCION listo
                                             Case 1  ' la nota es la tonica
                                                  armarAcorde(res ,-9, -4, 0) '  Eb,<- Gb,<- C dism 1era inv
                                                  
                                             Case 2  ' es la 3era
                                                  armarAcorde(res,9, 3,0) ' -> [Eb]-> Gb->C   menor 1 5 ok
                                                  
                                             Case 3 '  es la 4ta sus4 suspendida remplaza la 3era e invertida 4ta justa 2.5 tonos o 5 semitonos
                                                  armarAcorde(res ,7 , 1, 0) '  [F] -> Gb-> C menor 1 , 5 , ? Eb-> F seria 4ta
                                                  ' es igual que para mayor es unica tanto para mayor como menor
                                             Case 4 '  es la 5ta e invertida de una disinuida
                                                  armarAcorde(res ,-3 , 6 , 0) ' Eb <- [Gb]-> C mayor 3, 1  DE QUINTA BAJO A 3ERA Y LUEGO sube a TONICA
                                             Case 5 '  es la 6ta del acorde disminuido
                                                  armarAcorde(res ,-6 , 3, 0) ' Eb<-[A]->C  DE 6TA BAJO A 3ERA Y LUEGO TONICA
                                             Case 6  ' es la 7ma de un acorde disminuido
                                                  armarAcorde(res ,-8 ,1 , 0) ' Eb<-[B]->C ' DE 7MA BAJO A 3ERA Y LUEGO TONICA sin la 5ta
                                             Case 7  ' ES LA   NOVENA 9NA de una disminuida
                                                  armarAcorde(res ,-11 ,10 , 0) ' Eb<-[D]->C ' DE 9NA BAJO A 3ERA Y LUEGO TONIA
                                             End Select
                                             
                                             
                                        Case 1009
                                             acordeNro=9
                                             Select Case res '''ACORDES DISMINUIDO 2da INVERSION listo
                                             Case 1  ' la nota es la tonica
                                                  armarAcorde(res ,3, -4, 0) '  Gb, C , Eb dism 2da inv
                                             Case 2  ' es la 3era
                                                  armarAcorde(res,-3,-9 ,0) ' ->  Gb<-C<-[Eb]   DISM  ok
                                             Case 3 '  es la 4ta sus4 suspendida remplaza la 3era e invertida 4ta justa 2.5 tonos o 5 semitonos
                                                  armarAcorde(res ,-6 , -10, 0) '   -> Gb<-C<-[F] menor 1 , 5 , ? Eb-> F seria 4ta
                                                  '
                                             Case 4 '  es la 5ta e invertida de una disminuida
                                                  armarAcorde(res ,9, 6 , 0) ' [Gb]-> C->Eb  mayor 3, 1  DE QUINTA Arriba tonica y LUEGO sube a 3era
                                             Case 5 '  es la 6ta del acorde disminuido invertido
                                                  armarAcorde(res ,6 , 3, 0) ' [A]->C->Eb  DE 6TA sube A tonica  Y LUEGO sube a 3era
                                             Case 6  ' es la 7ma de un acorde disinuido invertido
                                                  armarAcorde(res , 4 ,1 , 0) ' [B]->C-> Eb' DE 7MA sube  A tonica Y LUEGO sube  3ERA, SIN 5TA
                                             Case 7  ' ES LA   NOVENA 9NA de una disminuida invertida
                                                  armarAcorde(res ,13 ,10 , 0) ' [D]->C->Eb' DE 9NA BAJO A 3ERA Y LUEGO TONIA (13 O 1 A Eb)
                                             End Select
                                             
                                             
                                             ' ------------aumentada
                                        Case 1010
                                             'AUMENTADA NO INVERSION Mayor   C E G# LISTO
                                             acordeNro=10
                                             Select Case res '''ACORDES MAYOR AUMENTADA SIN INVERTIR  terminado
                                             Case 1  ' la nota es la tonica C->E->G#
                                                  armarAcorde(res ,4, 8, 0) ' mayor 4, 7
                                             Case 2  ' es la 3era y no invertida
                                                  armarAcorde(res ,-4, 4, 0) ' C <- [E] -> G# mayor ,
                                             Case 3 '  es la 4ta sus4 suspendida remplaza la 3era y no invertida
                                                  armarAcorde(res , -5, 3, 0) '  C <- [F] <- G# mayor OK
                                             Case 4 '  es la 5ta y no invertida
                                                  armarAcorde(res , -4, -8, 0) ' C <- E <- [G#] mayor OK
                                             Case 5 '  es la 6ta del acorde mayor
                                                  armarAcorde(res , -5, -9, 0) ' C<-E<-[A]  DE 6TA OK
                                             Case 6  ' es la 7ma
                                                  armarAcorde(res , -7, -11, 0) ' C<-E<-[B] ' DE 7MA BAJO A 3ERA Y LUEGO TONICA
                                             Case 7  ' ES LA   NOVENA 9NA
                                                  armarAcorde(res , -10, -14, 0) ' C<-E<-[D] ' DE 9NA BAJO A 3ERA Y LUEGO TONIA
                                             End Select
                                             
                                             
                                             '-----------------------------------LISTO
                                        Case 1011
                                             'AUMENTADA 1ERA INVERSION MAYOR  E G# C ..-8 -4 0
                                             acordeNro=11
                                             Select Case res  ' LISTO
                                             Case 1 ' la nota es la tonica  E G# [C] ok  C es la mas aguda tonica en este
                                                  'caso y para abajo viene 1ero la 5ta y luego la 3era
                                                  armarAcorde(res ,-8, -4, 0) ''
                                             Case 2 ' la nota es la 3era en una invertida  [E] G# C ok  E es la mas grave en este caso y
                                                  armarAcorde(res ,4, 8, 0) ''
                                             Case 3 ' la nota es la 4ta en una invertida  [F] G# C ok  F la 4ta es la mas grave en este
                                                  
                                                  armarAcorde(res ,7, 3, 0) ''
                                             Case 4 ' la nota es la 5ta  de una mayor invertida  E<- [G#]-> C ok , G es la 5ta esta en el medio
                                                  
                                                  armarAcorde(res ,-4, 4, 0)
                                             Case 5 '  es la 6ta del acorde mayor invertida E [A] C
                                                  armarAcorde(res , -5, 3, 0) ' E<-[A]->C   3ERA -5 Y LUEGO TONICA +3
                                             Case 6  ' es la 7ma en un acorde mayor invertido , latonica la mas aguda el C
                                                  armarAcorde(res , -7, 1, 0) ' E<-[B]->C ' DE 7MA BAJO A 3ERA -7, Y LUEGO subo a TONICA +1
                                                  
                                             Case 7  ' ES LA   NOVENA 9NA de un mayor invertido
                                                  armarAcorde(res , -10, 10, 0) ' E<-[D]->C ' DE 9NA BAJO A 3ERA Y LUEGO TONIA , acorde muy abierto
                                                  
                                             End Select
                                             
                                             
                                             '------------LISTO
                                        Case 1012
                                             acordeNro=12
                                             ' AUMENTADA 2DA INVERSION MAYOR  G# C E  -4 0 4 la nota es la tonica LISTO
                                             Select Case res
                                             Case 1 '
                                                  armarAcorde(res ,4, -4, 0) '' ok
                                             Case 2 ' la nota es la 3era en una 2da invertida   G# C [E] ok
                                                  armarAcorde(res ,-8, -4, 0) ''
                                             Case 3 ' la nota es la 4ta en una 2da invertida   G# C [F] ok  F la 4ta es la mas aguda en este
                                                  'caso y para abajo vienen 1ero la 5ta y luego la tonica
                                                  armarAcorde(res ,-5 ,-9, 0) ''
                                                  
                                             Case 4 ' la nota es la 5ta  de una mayor 2da invertida   [G#]-> C-> E ok
                                                  armarAcorde(res ,8, 4, 0)
                                             Case 5 '  es la 6ta del acorde mayor 2da invercion [A] C E
                                                  armarAcorde(res , 3, 7, 0) ' [A]->C->E  TONICA +3, 3era 7
                                             Case 6  ' es la 7ma en un acorde mayor 2da invercion, latonica la mas aguda el C
                                                  armarAcorde(res , 1, 5, 0) ' [B]->C-E ' DE 7MA arriba tonica 1, 3era
                                                  
                                             Case 7  ' ES LA   NOVENA 9NA de un mayor 2da inversion, o sea tomo una 2da inversion y de ella la 9na
                                                  armarAcorde(res , 10,14,0) ' [D]->C->E ' DE 9NA arriba TONICA , y luego 3era acorde muy abierto
                                                  
                                             End Select
                                             
                                             
                                             
                                             
                                             ' -------------FIN TRIADAS --mas abajo estasn las sus2 son triadas tambien
                                             ' CUATRIADA
                                        Case 1013 ' mayor 7 no inversion
                                             acordeNro=13
                                             Select Case res '''ACORDES CUATRIADA SIN INVERTIR LISTO
                                             Case 1  ' la nota es la tonica
                                                  armarAcorde(res ,4, 7, 11) ' [C]->E->G->B mayor 4, 7 ,11
                                             Case 2  ' es la 3era y no invertida
                                                  armarAcorde(res ,-4, 3, 7) ' C <- [E] -> G-B mayor -4, 3 , 7
                                             Case 3 '  es la 4ta sus4 suspendida remplaza la 3era y no invertida
                                                  armarAcorde(res , -5, 2, 6) '  C <- [F] -> G->B mayor -5, 2 ,
                                             Case 4 '  es la 5ta y no invertida
                                                  armarAcorde(res , -3, -7, 4) ' C <- E <- [G]->B mayor -4, 3 ,  DE QUINTA BAJO A 3ERA Y LUEGO TONICA
                                             Case 5 '  es la 6ta del acorde mayor
                                                  armarAcorde(res , -5, -9, 2) ' C<-E<-[A]-B  DE 6TA BAJO A 3ERA Y LUEGO TONICA
                                             Case 6  ' es la 7ma
                                                  armarAcorde(res , -7, -4, -11) ' C<-E<-G<-[B] ' DE 7MA BAJO A 5TA Y LUEGO 3ERA Y TONICA
                                             Case 7  ' ES LA   NOVENA 9NA
                                                  armarAcorde(res , -10, -7, -14) ' C<-E<-G<-[D] ' DE 9NA BAJO A 3ERA Y LUEGO TONIA
                                             End Select
                                             
                                             
                                             '------------
                                        Case 1014 ' mayor 7 1er inversion E,G,B,C
                                             acordeNro=14
                                             Select Case res
                                             Case 1 ' la nota es la tonica  E G B [C] ok  C es la mas aguda tonica en este
                                                  armarAcorde(res ,-8, -5, -1)
                                             Case 2 ' la nota es la 3era en una invertida  [E] G B C ok  E es la mas grave en este caso y
                                                  armarAcorde(res ,3, 7, 8)
                                             Case 3 ' la nota es la 4ta en una invertida  [F] G B C ok  F la 4ta es la mas grave en este
                                                  armarAcorde(res ,6, 2, 7)
                                             Case 4 ' la nota es la 5ta  de una mayor invertida  E<- [G]-> B ->C ok , G es la 5ta esta en el medio
                                                  'para arriba viene 1ero la tonica y para abajo la tercera se pasa 3era, tonica,0
                                                  armarAcorde(res ,-3, 4, 5)
                                             Case 5 '  es la 6ta del acorde mayor invertida E [A] B C
                                                  armarAcorde(res , -5, 2, 3) ' E<-[A]->C
                                             Case 6  ' es la 7ma en un acorde mayor invertido , latonica la mas aguda el C
                                                  armarAcorde(res , -4, -7, 1) ' E<-G<-[B]->C '
                                                  
                                             Case 7  ' ES LA   NOVENA 9NA de un mayor invertido
                                                  armarAcorde(res , -7, -10, -3) ' E<-G-B-[D]->C
                                                  
                                             End Select
                                             ' ---------------------- HASTA ACA
                                             
                                        Case 1015 ' es tonica MAYOR 7 2da inv G,B,C,E
                                             acordeNro=15
                                             Select Case res
                                             Case 1 ' la nota es la tonica en un  acorde en 2da inversion  G, B, [C], E  OK
                                                  armarAcorde(res , -5, -1, 4)
                                             Case 2 ' la nota es la 3era en una 2da invertida   G B C [E] ok
                                                  armarAcorde(res ,-9, -5, -4) '' hacia abajo podria poner 3era -8, 5ta -5, 0 listo
                                             Case 3 ' la nota es la 4ta en una 2da invertida   G B C [F]  ok
                                                  armarAcorde(res ,-10 ,-6, -5) '' hacia abajo podria poner tonica  -5, 5ta -10, 0
                                             Case 4 ' la nota es la 5ta  de una mayor 2da invertida   [G]-> B->C-> E ok
                                                  armarAcorde(res ,4, 1, 4)  '
                                                  
                                             Case 5 '  es la 6ta del acorde mayor 2da invercion [A] B C E
                                                  armarAcorde(res , 2, 3, 7) ' [A]->B->C->E  TONICA +3, 3era 7
                                             Case 6  ' es la 7ma en un acorde mayor 2da invercion, la tonica la mas aguda el C
                                                  armarAcorde(res , 1, 5, 3) ' [B]->C->E->G
                                                  
                                             Case 7  ' ES LA NOVENA 9NA de un mayor 2da inversion, G, B, C, D o D, B, C, E ?
                                                  armarAcorde(res , 9,10,14) ' [D]->B->C->E
                                                  
                                             End Select
                                             
                                        Case 1016 'mayor 7 3era inversion B,C,E,G
                                             acordeNro=16
                                             armarAcorde(res , -1, 4, 7)
                                             
                                             ' --Menor 7 o m7--------------
                                        Case 1017
                                             acordeNro=17
                                             armarAcorde res ,3, 7, 10 ' menor 3,7,10  ej D:  D, F, A, C , la mas aguda
                                             
                                        Case 1018
                                             acordeNro=18
                                             armarAcorde res , -9, -5, -2 ' F, A ,C, D ' menor 1era inversion
                                             
                                        Case 1019
                                             acordeNro=19
                                             armarAcorde res ,-5, -2, 3 ' A ,C , D, F  ' menor 2da inversion
                                             
                                        Case 1020
                                             acordeNro=20
                                             armarAcorde res , -2, 3, 7 ' C , D, F, A ' menor 3era inversion, la mas grave
                                             
                                             '---Menor7 b5  m7b5 o
                                        Case 1021
                                             acordeNro=21
                                             armarAcorde res ,3, 6, 10 ' menor 3,7,10  ej D:  D, F, Ab, C
                                             
                                        Case 1022
                                             acordeNro=22
                                             armarAcorde res , -9, -6, -2 ' F, Ab ,C, D ' menor 1era inversion
                                             
                                        Case 1023
                                             acordeNro=23
                                             armarAcorde res ,-6, -2, 3 ' Ab ,C , D, F  ' menor 2da inversion
                                             
                                        Case 1024
                                             acordeNro=24
                                             armarAcorde res , -2, 3, 6 ' C , D, F, Ab ' menor 3era inversion
                                             
                                             ' ----Dom7 o 7 ---------------
                                        Case 1025
                                             acordeNro=25
                                             armarAcorde  res, 4, 7, 10 ' 7   C(0),E(4),G(7),Bb(10)  0,4,7,10  sin inversion
                                             
                                        Case 1026
                                             acordeNro=26
                                             armarAcorde  res,-8,-5,-2 ' E(-8),G(-5),Bb(-2),C(0)   1era inversion
                                             
                                        Case 1027
                                             acordeNro=27
                                             armarAcorde  res,-5,-2, 4           'G(-5) Bb(-2) C E(4) 2da inversion
                                             
                                        Case 1028
                                             acordeNro=28
                                             armarAcorde  res,-2, 4, 7         'Bb(-2) C E(4) G(7) 3ERA INVERSION
                                             ' ----Dom7a o 7#5 7+5 ---------------
                                        Case 1029
                                             acordeNro=29
                                             armarAcorde  res, 4, 8, 10 ' 7   C(0),E(4),Ab(8),Bb(10)  0,4,7,10  sin inversion
                                             
                                        Case 1030
                                             acordeNro=30
                                             armarAcorde  res,-8,-4,-2 ' E(-8),Ab(-4),Bb(-2),C(0)   1era inversion
                                             
                                        Case 1031
                                             acordeNro=31
                                             armarAcorde  res,-4,-2, 4   'Ab(-4) Bb(-2) C E(4) 2da inversion
                                             
                                        Case 1032
                                             acordeNro=32
                                             armarAcorde  res,-2, 4, 8   'Bb(-2) C E(4) Ab(8) 3ERA INVERSION
                                             
                                             
                                             
                                             '---Dis7-------------------------
                                             
                                        Case 1033
                                             acordeNro=33
                                             armarAcorde res ,3, 6, 9 ' DIS 3,6,9  ej D:  C, Eb, Gb, A
                                             
                                        Case 1034
                                             acordeNro=34
                                             armarAcorde res , -9, -6, -3 ' Eb, Gb ,A, C ' DIS 1era inversion
                                             
                                        Case 1035
                                             acordeNro=35
                                             armarAcorde res ,-6, -3, 3 ' Gb ,A , C, Eb  ' Dis 2da inversion
                                             
                                        Case 1036
                                             acordeNro=36
                                             armarAcorde res , -3, 3, 6 ' A , C, Eb, Gb ' Dis 3era inversion
                                             
                                             mensajeEstado="Solo caso Tonica"
                                             '---------------------Mayor 6ta ' CEGA , C-A INTERVALO DE 6TA
                                             'https://javi29clases.blogspot.com/2012/07/acordes-mayores-con-sexta-6-en-piano.html
                                             'Posición Fundamental: Formados por Tónica, su 3ra Mayor, su 5ta justa y su 6ta
                                             'inversión desde 3ra:  3ra Mayor , 5ta justa, 6ta y Tónica(1ra)
                                             'inversión desde su 5ta: 5ta justa, 6ta,  Tónica y su 3ra Mayor
                                             'inversión desde su 6ta: 6ta,  Tónica,   su 3ra Mayor y su 5ta justa
                                        Case 1037 '
                                             acordeNro=37
                                             armarAcorde res ,4,7,9   ' C,E,G,A ....C6
                                             mensajeEstado="Solo caso Tonica"
                                        Case 1038 ' 1ERA INVERSION
                                             acordeNro=38
                                             armarAcorde res ,-3,-5,-8   ' E,G,A,C ...C6/E E-C INTERVALO DE 6TA
                                             mensajeEstado="Solo caso Tonica"
                                        Case 1039 ' 2DA INV
                                             acordeNro=39
                                             armarAcorde res ,-3,-5,4   ' G,A,C,E ...C6/G G-E INT 6TA
                                             mensajeEstado="Solo caso Tonica"
                                        Case 1040 '3ERA INV
                                             'https://javi29clases.blogspot.com/2012/07/acordes-mayores-con-sexta-6-en-guitarra.html
                                             acordeNro=40
                                             armarAcorde res ,-3,4,7   ' A,C,E,G ...C6/A =Am7, Am7/C=C6
                                             mensajeEstado="Solo caso Tonica"
                                             '--------------------------------
                                             ' -----------------------Sus2 triada
                                        Case 1041   'Sus2,"No inv")  ' triada
                                             acordeNro=41
                                             armarAcorde(res ,2, 7, 0) ' CSus2 C D G
                                             mensajeEstado="Solo caso Tonica"
                                        Case 1042  ' Sus2,"1era inv o 6")  ' triada  D G C
                                             acordeNro=42
                                             armarAcorde(res ,-10, -5, 0) 'Csus2/D
                                             mensajeEstado="Solo caso Tonica"
                                        Case 1043 'Sus2,"2da inv")  ' triada G C D
                                             acordeNro=43
                                             armarAcorde(res , 2, -5, 0) 'Csus2/G
                                             mensajeEstado="Solo caso Tonica"
                                             '--------------fin sus2 triada
                                             ' Acodes No Diatonicos https://guitarmonia.es/los-acordes-bvii-y-bviimaj7/
                                             ' bVII bemol septimo grado triada 1ERA INVERSION
                                        Case 1044 '' B, D ,F -> Bb, D, F -> D, F, Bb  (GRADO, 5TA, 3ERA) Bb semitono mas alto
                                             acordeNro=44
                                             armarAcorde(res ,-8, -5, 0)                                    '  F  5 semi tono abajo
                                             mensajeEstado="Solo caso Tonica"
                                        Case 1045
                                             acordeNro=45
                                             armarAcorde(res ,-5, -8, -1) ' 1era inversion  Bb y A juntos...¿? o -13
                                             mensajeEstado="Solo caso Tonica"
                                        Case 1046
                                             mensajeEstado="No Implementado"
                                        Case 1047
                                             mensajeEstado="No Implementado"
                                        Case 1048
                                             mensajeEstado="No Implementado"
                                        Case 1049
                                             mensajeEstado="No Implementado"
                                        Case 1050
                                             mensajeEstado="No Implementado"
                                        Case 1051
                                             mensajeEstado="No Implementado"
                                        Case 1052
                                             mensajeEstado="No Implementado"
                                        Case 1100 ' es Salir
                                             Delete_Menu (hpopup1)
                                             Close_Window(hpopup1)
                                             Close_Window(haco)
                                             
                                        End Select
                                        ' grabacion en Roll y track
                                        Dim As INTEGER vacio
                                        ' estoyEnOctava cuenta las octavas desde 1 a 9, pero por eo el 1er vacio ocurre en 12
                                        ' luego son: 25,38,52,64,77,90,103..es la ultima de 103 a 115 es una octava que nos usa
                                        ' para notas pero si para este control al notener notas no hay acorde ni tampoco vacio
                                        ' que seria el 116 qu enoexiste....
                                        vacio= 12 +(estoyEnOctava-1)*13 ' vacio lim inferior d ela octava que sobra arriba
                                        ' OCTAVA 8->103 --- OCTAVA 6 -> 77
                                        ' marcamos en el interespacio con 201 en pb para indicar que hay acorde
                                        ' la info restante la ponemos arriab de todo en la octava que no se usa..
                                        ' o sea estoy indicando que en esta octava y en esta posicion hay un acorde
                                        ' y solo puede ahber uno de modo que la relacion es 1:1
                                        ' estoyEOCtava y acordeNro y la RollNota  dan el acorde compelto
                                        'Dim NotaAcorde As String
                                        'NotaAcorde=NotasGuia(nsE-1) ' c,c#,d,d#..etc
                                        ' 26-01-2022 por choque con escalas cambio inst a pb
                                        ''Print #1,"CARGO EN .PB EL 201 ,VACIO,indicePos nVerCifradoAcordes "; vacio, indicePos,nVerCifradoAcordes
                                        Roll.trk(indicePos, vacio).pb=201  ' codigo de lugar en octavas de roll
                                        NADACARGADO=FALSE
                                        
                                        ' CALCULO DE POSICION DE LA INFORMACION DE ACORDES:
                                        ' sobra desde -> [ 11 + (hasta-2)*13+1 ],  hasta -> [11+ (hasta -1)*13]
                                        ' en este caso default ->11+ 6*13 +1=90  ==> 11 + 7*13=102
                                        ' PARA EL MAXIMO SERIA
                                        ' sobra desde -> [ 11 + (hasta-2)*13+1 ],  hasta -> [11+ (hasta -1)*13]
                                        ' en este caso default 9-2 ->11+ 7*13 +1=103  ==> 11 + 8*13=115
                                        ' O sea maximo desde 103 a 115 son las posiciones libres...
                                        ' vamos a reservar en una posicion dada para la info de acordes por ejemplo en la
                                        ' maxima 103 para octava0,104 octava1,105 octava2, 106 oct3,107 oc4,108 oct5
                                        ' 109 oct6, 110 oct 7...ergo quedan libres 111,112,113,114,115
                                        ' (===> USARE LA POSIION 115 PARA INFORMAR SI LA COLUMNA TIENE AL MENOS UNA NOTA  SINO SERA CERO)
                                        ' 1) => vacio=11 + (hasta-2)*13+1 ' 90 es para la 1er octava , defULT 3,4,5,6 APARECEN
                                        ' EN GRAFICO, PERO SON LAS OCTAVAS 4,5,6 Y7 4 ES LA 1ER OCTAVA DE LO QUE SE MUESTRA
                                        ' 5 LA 2DA Y ASI SUCECIVAMENTE, ERGO la posicion es en vez de 90
                                        Dim As Integer verticalEnOctavaVacia '  6-4 =2
                                        ' 90,91,92,93,95 la default tomara la posicion vertical
                                        ' 2) => verticalEnOctavaVacia= vacio + estoyEnOctava - desde
                                        ' en un solo paso, linea de la octava libre que contendra la info dela corde:
                                        ' hasta=8 ,desde=4 ... 90 +
                                        verticalEnOctavaVacia= 12 + (hasta-2)*13 + estoyEnOctava - desde ' 90 + 6 - 4=92
                                        ' para la octava cero su info de acorde se escribe en 90+0-0 = 90
                                        ' par alñ octava 1    su info de   "     "  "         90+1-1 = 90
                                        ' coinciden proque las 2 son la 1er octava y la inferior
                                        ' para el caso de 4 a 8 que se analiza, ej: la octava 5 estaria
                                        ' 90 + 5 -4 =91 , y es correcto porque es la 2da octava siendo al 1era del intervalo
                                        ' la octava 4.
                                        Roll.trk(indicePos,verticalEnOctavaVacia ).nota = CUByte(RollNota)
                                        Roll.trk(indicePos,verticalEnOctavaVacia ).dur  = CUByte(acordeNro)
                                        Roll.trk(indicePos,verticalEnOctavaVacia ).vol  = CUByte(estoyEnOctava) ' para pasar a Track
                                        Roll.trk(indicePos,verticalEnOctavaVacia ).pb   = 202 ' codigo de exsitencia de cifrado en el cabezado
                                        ' por cada 201 en el INTERESPACIO hay un 202 de una octava de roll , en track solo
                                        ' existe el 202 en el encabezado
                                        ' con esta info reconstruyo el acorde que luego muestro solo en la octava
                                        ' la octava la se por donde esta el 201 no hace falta guardarla, peRo para pasarla a track si
                                        ' hace falta!! 27-01-2022 -. YA INCORPORADO A TRACK
                                        ' Lo maximo que uso son 8 posiciones para las octavas de 0 a 7 o 1 a 8 , como tengo 13
                                        ' posiciones verticales en la ultiam octava me quedan 5 posiciones libres y tambien
                                        ' como la estructura dat tiene 6 campos me quedan 2 campos en las 8 primeras
                                        ' y todas las 6 en las 5 siguietnes = 46 sitios donde poner informaicon para una posicion dada
                                        ' las repeticiones las colocaremos en la 1era de la posicion libre o sea en este caso
                                        ' la posicion 98 como si fuera una octava 9 ficticia...las repeticiones no dependen de la
                                        ' octava todas las pisas se repiten al unisono. solo hace falta inforamcion
                                        ' arriba en al octava que no se usa.
                                        
                                        ' en uso.
                                        /'If nota3era <> 0 Then
                                        nota3era= lugarNota(deltanota(aconro))
                                        
                                        End If
                                        If nota5ta <> 0 Then
                                        nota5ta= lugarNota(nota5ta)
                                        End If
                                        If nota7ma <> 0 Then
                                        nota7ma= lugarNota(nota7ma)
                                        End If
                                        '/
                                        '''' DUR=0
                                        Delete_Menu (hpopup1)
                                        Close_Window(hpopup1)
                                        Close_Window(haco)
                                        Exit Do
                                        
                                   End If
                                   
                              Loop
                              Print #1,"EXIT LOOP 3 ) maxpos fin acordes  ", Maxpos
                         End If
                         '=========================================================================
                         ' [[[[18-01-2022 menu alternativo con las 58 formas de acorde jjj
                         '  cambiar todo los popup menus por solamente un scroll ...futuro]]]
                         /'
                         If MultiKey(SC_LSHIFT) And MouseButtons And 2 Then 'yyy
                         
                         
                         pasoZona1=0:pasoZona2=0
                         Dim As Integer event,Posx,Posy
                         ScreenControl GET_WINDOW_POS, x0, y0
                         '  Print #1,"x0 ,y0 en menu contextual " ,x0,y0
                         '  Print #1,"mousex ,mousey en menu contextual ", mousex,mousey
                         '  Print #1,"Posx ,Posy en menu contextual ", Posx ,Posy
                         '  Print #1,"ANCHO ,ALTO en menu contextual ", ANCHO ,ALTO
                         '  Print #1,"mxold, myold ", mxold,myold
                         '  Print #1,"nmxold, nmyold ", nmxold,nmyold
                         '
                         ' You'd have to get the thread id of the graphics window (GetWindowThreadProcessId),
                         ' set a WH_GETMESSAGE hook with that thread id and then process the command messages
                         ' in your hook function. chino basico je                                                                  'WS_THICKFRAME
                         Dim As hwnd haco
                         Posx=x0 +mousex -anchofig
                         Posy=y0 +mousey -40
                         If mousex -anchofig > (ANCHO-mxold)* 3/5 Then
                         Posx=x0+(ANCHO-mxold)* 3/5
                         End If
                         If mousey -40 > (ALTO-myold) *3/5 Then
                         Posy=y0+(ALTO-myold)*3/5
                         End If
                         ' determinacion de la posicion y duracion en el click del mouse...igual que en Sc_Z
                         indicePos=(mousex- gap1 )/anchofig + posishow
                         '  Print #1,"ACORDES: indicePos ",indicePos
                         Rolldur = CInt(Roll.trk(indicePos,(12-nsE +(estoyEnOctava -1) * 13)).dur)
                         Rollnota= CInt(Roll.trk(indicePos,(12-nsE +(estoyEnOctava -1) * 13)).nota)
                         If Rollnota = 0 Or Rollnota=181 Or Rolldur=0 or Rolldur=181 Then ' construimos acorde donde no haya nada
                         Rollnota = nsE
                         Roll.trk(indicePos,(12-nsE +(estoyEnOctava -1) * 13)).nota = CUByte(nsE)
                         Roll.trk(indicePos,(12-nsE +(estoyEnOctava -1) * 13)).dur = CUByte(DUR)
                         Rolldur=DUR
                         Vaciodur= TRUE
                         End If
                         If DUR <> Rolldur And DUR > 0 Then
                         Roll.trk(indicePos,(12-nsE +(estoyEnOctava -1) * 13)).dur = CUByte(DUR)
                         Vaciodur= TRUE ' cambio la duracion se necesita un RecalCompas
                         Rolldur=DUR
                         DUR=0
                         End If
                         '  Print #1,"ACORDES: Rolldur ",Rolldur
                         '  Print #1,"ACORDES: nsE ",nsE
                         '  Print #1,"ACORDES: nR ",nR
                         '  Print #1,"ACORDES: PianoNota del piano ",PianoNota
                         '  Print #1,"ACORDES: vovlemos a nR  ",PianoNota + SumarnR(PianoNota)
                         ' nsE,nR y PianoNota se calculan en creaPenta..solo depende de mousey
                         ' aunque de click derecho no importa el mouse y no depende del click
                         'PianoNota=(12-nsE +(estoyEnOctava -1) * 13) ' es nR ya lo tengo
                         ' indice de la nota en el vector = nR,vertical como NA NB
                         ' determinacion de la notapiano...
                         ' calcualdo en CreaPenta -> PianoNota= nR - restar (nR) esto para el teclado real pero en roll es nR
                         ' trabajo con Pianonota y luego convietrto a nR de nuevo...,con Pianonota
                         ' para reconvertir volver debo usar SumaNr
                         
                         
                         ' haco = OpenWindow("Acordes", x0+Posx ,y0+Posy,40,40,WS_VISIBLE Or WS_THICKFRAME , WS_EX_TOPMOST ) 'Or WS_EX_TRANSPARENT  )
                         ' VALOR POR OMISION  NOTA ORIGEN O DE COMIENZO -> 1 tonica
                         
                         ' --------------- 18-01-2022
                         
                         
                         '----------------
                         haco = OpenWindow("Acordes",Posx ,Posy,anchofig*6,720, , WS_EX_TOPMOST  )''Or WS_EX_TRANSPARENT  )
                         hwndListBox= ListBoxGadget(4,10,20,240,650,LBS_EXTENDEDSEL Or LBS_DISABLENOSCROLL  Or WS_VSCROLL Or WS_HSCROLL Or LBS_WANTKEYBOARDINPUT )
                         UpdateInfoXserver()
                         WindowStartDraw(haco)
                         fillrectdraw(2,2,&hffffff)
                         TextDraw(2,2,"[Lista Acordes]",&hffffff)
                         StopDraw
                         
                         
                         ButtonGadget(2,530,30,50,40," OK ")
                         '       ButtonGadget(3,530,90,50,40,"+Pag")
                         #Ifdef __FB_WIN64__
                         SetFocus (hwndListBox)
                         SetForegroundWindow(haco)
                         #Else
                         gtk_widget_grab_focus(GadgetID(4))
                         #EndIf
                         Do
                         
                         Var eventHaco= waitEvent
                         
                         If eventHaco=eventgadget Then
                         
                         If eventnumber()=2 Then
                         'Instru = GetItemListView()
                         ' print #1,"in = ",in
                         ' If instru=0 Then  instru=1 EndIf
                         
                         ' If in >= 1 And in <=127 Then
                         '   instru = IndiceInstAlfa(instru)
                         ' EndIf
                         '''               instru=instru + 1
                         ''   If instru > 1 Then
                         Close_Window(haco)
                         Exit Do
                         ''    EndIf
                         End If
                         
                         End If
                         
                         Sleep 1
                         
                         Loop
                         
                         
                         End If
                         '/
                         s2=0 :s1= 0 ' 10-12-2021 wheel no se movia ** ES SUFICIENTE??? CUANDO NO SE MOVIA??
                         '                      RECORDDAR TEST CASE
                         ' lockip=0   ' 10-12-2021 wheel no se movia ***JMG OJO JODE INTERLINEADO VER MAS COMENTADO
                         
                         ' ========================================================
                         ' SELECCION DE ZONA PARA TRASPONER NOTAS SI ESTA MUY CERCA DE UNA NOTA LA BUSCA Y SUENA
                         ' SOLO SELECCIONO PASO DESDE HASTA y/o NOTA.
                         ' usaremos tambien (en desarrollo futuro) para borrar un intervalo ya sea de
                         ' la octava elegida o todas las octavas o desde una nota hasta otra ....¿?
                         ' clave DEVF (desarrollo futuro)
                         ' esto funciona solo en modo lectura asi que lo movere ahi
                         '
                         /'  PASOZONA 1 Y 2 LO MOVEMOS MAS ABAJO PARA QUE FUNCIONE PARA CUELQUIER COMMEDIT
                         ''' 15-05-2026
                         If MultiKey(SC_CONTROL) And MouseButtons= 1 And (pasoZona1 = 0 or pasoZona2 =0) Then '' FIX 20-03-2026
                         If SelGrupoNota=2  Then 'ALT-O con grupo
                         correcciondeNotas(Roll)
                         SelGrupoNota=3':indXjreset=0 'en vez de usar flechas un ctrl+click donde se desea
                         Exit Do
                         End If
                         If numero > 0 Then
                         '' Print #1,"SALE POR NUMERO > 0 ",NUMERO
                         Exit Do
                         EndIf 'EVITA ENTRAR A DEFINIR ZONA SI YA LA DEFINIO Y SI VOY A PULSAR EN POSINUEVA
                         ' el numero es la cntidad de copias y eso va  despues de definir la zona una vez
                         ' definida numero es >0 y no se permite cambiar nada sino el proceso candela
                         ' para eso esta Q para volver a emprezar desde cero.
                         If pasoZona1 > 0 And pasoZona2 > 0 Then
                         '' Print #1," 1 SALE LOS 2 PASOZONA SON > 0 ",pasoZona1, pasoZona2
                         Exit Do
                         End If
                         ' asi evitamos que haga ctrl click cuando deberia dar C+click para copiar
                         ' si no el programa cancela...
                         ' que el grupo se mueva
                         Dim As Integer pasox, pasoy, pasonR
                         '''no deberia ser nro ticks sin importar el anchode la figura¿?
                         pasox=(mousex- gap1 )/anchofig  + posishow '' porque / anchofig no deberia ser nro ticks sin importar el anchode la figura¿?
                         If pasox <=0 Then
                         pasox=1
                         End If
                         pasoy=nsE
                         ' ------------- SI ESTA MUY CERCA DE LA NOTA SUENA Y LA TOMA COMO pasoZona
                         '--- BuscarNota tambien detectara si es unasecuencia manual o de ejecucion con N
                         Dim As Integer lcurpos,lnotacur,  resultado
                         lcurpos=(mousex -gap1)/anchofig
                         lnotacur=nsE
                         resultado= BuscarNota (1,lcurpos, lnotacur) ' +-20 ticks
                         If resultado =0 Then
                         pasox=lcurpos +posishow
                         ' no interesa un sonido exacto de la nota con patch ni duracion solo es una notificacion
                         ' que se selecciono una nota en su posicion exacta
                         Dim k1 As Integer
                         k1=CInt(pmTk(0).portout)
                         resultado=CheckPortout(k1)
                         If resultado=0 Then
                         noteon(cubyte(PianoNota),80,pmTk(0).canalsalida,k1,1,1)
                         duracion(Timer, 1.0 ) '  un seg
                         noteoff(cubyte(PianoNota),40,pmTk(0).canalsalida,k1,1,1)
                         End If
                         End If
                         '-------------
                         'print #1,"pasoy nsE=",pasoy
                         If trasponer=1 Then '03-02-2022 sin grupo
                         correcciondeNotas(Roll)
                         End If
                         If pasoZona1 = 0 Then  ' selecion 1er posicion de la zona
                         pasoZona1=  pasox ' pos de la 1er ventana m lugar lejos de una nota
                         If pasoZona1 < gap1 Then ''14-05-2026
                         pasoZona1= gap1
                         End If
                         
                         pasoNota=0
                         '' print #1,"A SALIMOS pasoZona1= ";pasoZona1;" pasoNota=";pasoNota
                         Sleep 200 :Exit Do
                         End If
                         
                         If pasoZona1 > 0 And pasoZona1 <> pasox Then ' posicion 2 de la zona
                         pasoZona2 = pasox ' tratamos de no perder el off1 si justo el off1 es limite de zona
                         ' determinar si la ultima nota de la secuencia entra en la zona y si es asi trasponer hasta maxpos
                         ' incluyendo el fin 182 ||, para ello vamos de derecha a izquierda buscando un off1 y un 182
                         If pasoZona2 > pmTk(ntk).MaxPos Then ''14-05-2026
                         pasoZona2=pmTk(ntk).MaxPos
                         End If
                         Dim As Integer i1finsec,i1,jpt, jptfinsec, fin, i1182,jpt182
                         For jpt=Maxpos To pasoZona2 Step -1
                         For i1=NB To NA-13
                         If Roll.trk(jpt,i1).dur=182 Then
                         i1182=i1
                         jpt182=jpt
                         End If
                         
                         If Roll.trk(jpt,i1).onoff=1 Then
                         i1finsec=i1
                         jptfinsec=jpt
                         End If
                         Next i1
                         Next jpt
                         'necesito cuanto dura la ultima nota pufff
                         If jpt182 > 0 And jpt182 > pasoZona2  And  jptfinsec + 20 > jpt182 And jptfinsec > pasozona2 Then
                         ' estamos en el  caso,  jptfinsec + 6 daria la posicin del 182, con 20 la debe superar
                         ' cambiar pasozona2 para que incluya el 182
                         pasoZona2=jpt182+font/2 ' el largo en pizxels de la figura || debemos saberla y tomar la mitad
                         'podria ser font/2
                         End If
                         ' si no hay 182 no tien sentido el programa deberia corregir ya gregar el 182 tal vez en la carga
                         ' del archivo 11-02-2026 VER
                         pasoNota=0
                         print #1,"B SALIMOS pasoZona2=",pasoZona2;" pasoNota=";pasoNota
                         Exit Do
                         End If
                         If pasoZona1=pasoZona2 And pasoNota<>pasoy Then
                         pasoNota=nsE
                         '' print #1,"C SALIMOS pasoNota=",pasoNota
                         Exit Do
                         ' Else  12-02-2026 creo que no va kokito
                         '    pasoNota=0  12-02-2026
                         End If
                         
                         If pasoZona1 > 0  And pasoZona1 = pasox Then ' la zona es solo  1 sola columna
                         pasoZona2= pasox
                         pasoNota=0 ' 28-06-2021 mueve acorde si existe , sino meuve nota
                         '' print #1,"D SALIMOS pasoZona1 iguales pasoZona2= "; pasoZona2;" pasoNota=";pasoNota
                         Exit Do
                         End If
                         
                         End If
                         '/
                         
                         
                         
                         ' FIN SELECION ZONA
                         ' cambio de lugar ...
                         ' 24-06-2021 espaciado de lineas (1)
                         'If MultiKey(SC_CONTROL) And lockip=0  Then
                         '    deltaip=0
                         '    incWheel=0
                         '    lockip=1
                         '    Exit Do
                         '
                         'EndIf
                         
                         '            <===== RESIZE ===================>
                         If resize = TRUE And usarmarco=0 Then ' <=====  MOVER Y REDIMENSIONAR LA PANTALLA NO TAN FACIL
                              'CLICKEAR CERCA DEL CENTRO Y DRAGAR DERECHA IZQUIERDA ARRIBA ABAJO
                              m.res = GetMouse( m.x, m.y, m.wheel, m.buttons, m.clip )
                              If m.buttons = 1 And (m.x > 5 ) And (m.y > 5 ) Then
                                   'dim as integer desktopwidth,desktopheight
                                   
                                   ScreenControl(fb.GET_WINDOW_HANDLE,IhWnd)
                                   Dim As hWnd hwnd = Cast(hwnd,IhWnd)
                                   ' m.x The new position of the left side of the window.
                                   ' m.y The new position of the top of the window.
                                   ' 07-08-2021 cambien m.x/2 y m.y/2  por 1 y 1
                                   
                                   MoveWindow( hWnd , 1, 1 , ANCHO - mxold, ALTO - myold, TRUE )
                                   mxold=m.x
                                   myold=m.y
                              End If
                              
                              
                              Exit Do
                              
                         End If
                         '' 26-01-2022 espaciado de lineas (1) movido desde 2190 afecta a acordes
                         '''pulsar solo W MOUSE WHEEL SE HABILITA
                         If MultiKey(SC_W) And lockip=0   Then ' HABILITA INTERLINEADO 29-03-2026
                              trasponer=0
                              '''deltaip=0
                              incWheel=0
                              lockip=1
                              Exit Do
                         End If
                         ' 26-01-2022 espaciado de lineas (2) movido desde 2713 afecta a acordes
                         If MultiKey(SC_CONTROL) And lockip=1 And cargacancion=NO_CARGAR_PUEDE_DIBUJAR  Then
                              trasponer=0
                              If incWheel < 0 Then
                                   deltaipf=deltaipf + 1
                              End If
                              If Incwheel > 0 Then
                                   deltaipf=deltaipf - 1
                              End If
                              deltaip=deltaipf
                              incWheel=0
                              ' ojo con los Exit Do si por defautl entra al if y hace exit do
                              ' nunca ejecuta GetMouse y no anda el mouseButtons and 1 o sea el click
                              Exit Do '' se mete en el siguiente ALT y ajusta trasponer  en 1
                         End If
' trateremso que funciones para una sola nota al menos
                         If  MultiKey(SC_ALT) And (SC_O)Then 'TRASPONER NOTAS AISLADAS  1 O MAS RASPONER GRUPO
                               trasponer=1
                                 If instancia=ARG0_EN_LINEA Then
                                    mensajeEstado=" ALT-O "
                                 EndIf
                                 MENSAJE_TEMPORARIO = "{ TRASPONER CON ALT-O MARCANDO NOTAS}"
                                 menuNew =MENU_INICIAL
                         End If
                         
                         If  MultiKey(SC_CONTROL) And (SC_O)  Then ' 01-11-2025 habilitamos trasposicion sin rango con mouse
                              ' SON DOS CASOS SIN ZONA LUEGO DE CTRL-O MUEVE TODA LA SECUENICA CON FLECHAS UP Y DOWN
                              ' CON CTRL-O Y LUEGO UNA ZONA , MUEVE SOLO ESA ZONA
                              trasponer=3
                              menuNew=MENU_INICIAL 
                              ' ojo con los Exit Do si por defautl entra al if y hace exit do
                              ' nunca ejecuta GetMouse y no anda el mouseButtons and 1 o sea el click'
                         End If
                         
                         ' TRASPOSICION DE UNA SOLA NOTA MARCANDOLA CON NOTA= nota +12 ES NOTA +13 EMPIEZA EN 0
                         '=========================================================
                         ' tratremos de ahcerlo solo arrastrando el mouse! TRASPONERGRUPO
                         ' viene luego de apretar ALT-O 
                         If MultiKey(SC_LSHIFT ) And MouseButtons And 1 And trasponer=1 And suenaunavez=0 Then 'posiciona el cursor
                              ' habilito trasposicion de una sola nota, ejecuta solo con Ctrl-T previo y
                              ' las flechas up/down, habilitare dragado tambien 02-07-2021
                              '    pasoNota=nsE
                              ' Print #1,"MARCAR CON ALT Y nota +12 en UNA NOTA "
                             
                              Dim As Integer lcurpos, lnotacur
                              lcurpos=(mousex- gap1 )/anchofig
                              If lcurpos <= 0 Then
                                 lcurpos=1
                              EndIf
                              indicePos=lcurpos + posishow
  
                              mouseyOld=mousey
                              
                              '---------------------------para ticks nuevo codigo-----------------
                              estoyEnOctava  =1 + (PianoNota -12 + nsE)/13
                              Print #1,"idicePos,estoyEnOctava ",indicePos ,estoyEnOctava
                              lcurpos=(mousex -gap1)/anchofig '''19-07-2025
                              If lcurpos <= 0 Then
                                 lcurpos=1
                              EndIf  
                              '' curpos=indicePos - posishow
                              Print #1, "1 lcurpos o Col "; lcurpos
                              lnotacur=nsE
                              ''nsEelegida=nsE
                              Print #1,"lnotacur "; lnotacur
                              
                              resultado= BuscarNota (1,lcurpos, lnotacur, 1)
                              
                              'Print #1,"BuscarNota resultado,lcurpos,lnotacur ",resultado,lcurpos,lnotacur
                              'fileflush(-1)
                              
                              
                              If resultado = 1 Then
                                   Print #1,"BuscarNota sin resultados en mover una nota curpos notacur ",curpos,notacur
                                   Exit Do
                              Else
                                   indicePos=lcurpos + posishow
                                   ' Print #1, "(I)indicePos, lnotacur, lcurpos,posishow ",indicePos, lnotacur,lcurpos, posishow
                                   ' Print #1,"encontro onoff 2 " ,Roll.trk(indicePos, PianoNota+SumarnR(PianoNota)).onoff
                                   '------------------------------------------------------------------
                                   ' Print #1,"MARCAR CON ALT Y 13 UNA NOTA ,INDICEPOS",indicePos
                                   '    grupo de notas seleccionadas poniendo un 13 en nota
                                   RollNotaOld=RollNota
                                   nR=PianoNota + SumarnR(PianoNota) 'PianoNota el program siemprelo esta calculando por donde este el cursor

                                   ''statusBarGadget NO PUEDE IR EN UN THREAD CANCELA !!!
                                   '   If Roll.trk(indicePos,nR ).dur = 185 Then ' trasponer grupo no funciona para ejecuciones
                                   '    StatusBarGadget(BARRA_DE_ESTADO,"EN EJECUCIONES (N) USAR TRASPORTAR NOTAS SEPARADAS EN UN GRUPO DA ERRORES, USE POR ZONA" )
                                   '    SetForegroundWindow(hwndC)
                                   '     Exit Do
                                   '   EndIf
                                   
                                   'Print #1,"nota off2 encontrada Roll.trk(indicePos,nR ).nota ";Roll.trk(indicePos,nR ).nota
                                   Roll.trk(indicePos,nR ).nota = Roll.trk(indicePos,nR ).nota + 12 ' marcamos para mover 13 a 24
                                   'Print #1,"nota off2 SUMADA 12  Roll.trk(indicePos,nR ).nota ";Roll.trk(indicePos,nR ).nota
                                   If SelGrupoNota=0 Or SelGrupoNotaT=0 Then ' primer nota clickeada
                                        nROld=nR
                                        indicePosOld=indicePos ' sera la primer nota del grupo el X1 desde
                                   Else
                                        indicePosUltimaGrupo=indicePos
                                   End If
                                   RollDurOld=CInt(Roll.trk(indicePos,nR ).dur)
                                   onoff=CInt(Roll.trk(indicePos,nR ).onoff)
                                   acordeNro=CInt(Roll.trk(indicePos,nR).pb)
                                   ''' tener en cuenta que nR=(12-nsE) + (estoyEnOctava -1 ) * 13
                                   'entonces con el mouse podria mover la nota grafica poniEndo la dur en la nueva
                                   'posion nR y borrandola de la nr Old lo mismo con el off1 off2 y el resto!!
                                   
                                    Print #1,"MARCAR CON ALT Y + 12   nR ", nR
                                   SelGrupoNota =1
                                   
                                   '( note As ubyte, vel As UByte, canal As UByte, portsal As UByte,i1 As Integer)
                                   ' se escucha la nota a trasponer
                                   ''     abrirPortoutEjec(100)
                                   Dim k1 As Integer
                                   k1=CInt(pmTk(0).portout)
                                   portout=k1
                                   portsal=CUByte(portout)
                                   resultado=CheckPortout(k1)
                                   '----------
                                   If resultado =0 Then
                                        ChangeProgram ( pmTk(0).patch, pmTk(0).canalsalida, portout)
                                        Eco   (1,  pmTk(0).canalsalida,portout)
                                        Chorus(1,  pmTk(0).canalsalida,portout)
                                        suenaunavez=1
                                        noteon(cubyte(PianoNota),80,pmTk(0).canalsalida,portout,1,1)
                                        duracion(Timer, 0.5 ) '' valor fijo un corchea
                                        Print #1,"RollDurOld ",RollDurOld
                                        noteoff(cubyte(PianoNota),40,pmTk(0).canalsalida,portout,1,1)
                                   End If
                                   
                                   
                                   '----------
                                   trasponer=2 ' no deja entrar  de nuevo
                                   Print #1,"////trasponer=2 -> SelGrupoNota ",SelGrupoNota
                              End If
                         End If
                         

                         If (SelGrupoNota=1 )  Or  SelGrupoNota=3  And  (nR <> nROld Or  indicePos <> indicePosOld ) then
                              Print #1, "nROld, nR, nROld-nR,indepos ,indeposOld  "; nROld, nR,nROld-nR,indicepos, indiceposOld 
                              If  SelGrupoNota=3 Then
                                   '' es X1= IndicePosOld=X1
                                   '' es X2 = indicePos
                                   trasponerGrupo ( nR-nROld , Roll,encancion, indicePosOld, indicePosUltimaGrupo )
                                   SelGrupoNota=0
                              Else
                                   SelGrupoNota=2 ' asi solo ejecuta una sola vez
                                   SelGrupoNotaT=2
                              End If
                              trasponer=1 ' HABILITA DE NUEVO PARA MARCAR OTRAS NOTAS DEL GRUPO
                              suenaunavez=0
                         End If
                         ''  lurgo al detectar RELEASE del click izquierdo
                         ''   If mousey > 50 And SelGrupoNota=2 And( MouseButtons And 1) Then
                         ''      SelGrupoNota=3
                         ''   EndIf
                        
                         '-------------------- ERROR DE 10-12-2021
                         ''!!! NUNCA PONER UN EXIT DO POR UN ELSE O AL FIANL PORQUE NO SE PROCESA NADA DE LO QUE SIGUE!!!!
                         '------DEJO DE ANDAR SC_z POR QUE QUI HABIA UN EXIT DO
                    EndIf ''FIN COMEDIT=LECTURA
                    '_____________________________________________________________
                    '' >>>========FIN COMEDIT=LECTURA
                    '_____________________________________________________
                    ''ACA PONDREMOS PASOZONA1 Y 2 DEBERIA FUNCIONAR PARA TODO COMMEDIT ' 15-05-2026
                    ''------------------------------------------------------------------------
                    If MultiKey(SC_CONTROL) And MouseButtons= 1 And (pasoZona1 = 0 or pasoZona2 =0)  Then '' FIX 20-03-2026
                         ' deducir que hace pasoNota, creo que si el intervalo es cero o sea pasoZona1=pasoZona2
                         ' sepuede mover una nota o un acorde creo en trasponer...si pasonota=0 no hay una nota exacta o sea
                         ' es un acorde ....chan no me acuerdo como funcionaba seguir....
                         menuNew=MENU_INICIAL
                         If SelGrupoNota=2  Then 'ALT-O con grupo
                              Print #1,"  SelGrupoNota=2  alt-o "
                              correcciondeNotas(Roll)
                              SelGrupoNota=3':indXjreset=0 'en vez de usar flechas un ctrl+click donde se desea
                              Exit Do
                         End If
                         If numero > 0 Then
                              '' Print #1,"SALE POR NUMERO > 0 ",NUMERO
                              Exit Do
                         EndIf 'EVITA ENTRAR A DEFINIR ZONA SI YA LA DEFINIO Y SI VOY A PULSAR EN POSINUEVA
                         ' el numero es la cntidad de copias y eso va  despues de definir la zona una vez
                         ' definida numero es >0 y no se permite cambiar nada sino el proceso candela
                         ' para eso esta Q para volver a emprezar desde cero.
                         If pasoZona1 > 0 And pasoZona2 > 0 Then
                              '' Print #1," 1 SALE LOS 2 PASOZONA SON > 0 ",pasoZona1, pasoZona2
                              Exit Do
                         End If
                         ' asi evitamos que haga ctrl click cuando deberia dar C+click para copiar
                         ' si no el programa cancela...
                         ' que el grupo se mueva
                         Dim As Integer pasox, pasoy, pasonR, checkport
                         '''no deberia ser nro ticks sin importar el anchode la figura¿?
                         pasox=(mousex- gap1 )/anchofig  + posishow '' porque / anchofig no deberia ser nro ticks sin importar el anchode la figura¿?
                         If pasox <=0 Then
                              pasox=1
                         End If
                         pasoy=nsE
                         ' ------------- SI ESTA MUY CERCA DE LA NOTA SUENA Y LA TOMA COMO pasoZona
                         '--- BuscarNota tambien detectara si es una secuencia manual o de ejecucion con N
                         Dim As Integer lcurpos,lnotacur,  resultado
                         lcurpos=(mousex -gap1)/anchofig
                         If lcurpos <=0 Then
                            lcurpos=1
                         EndIf
                         lnotacur=nsE  '' pasoy
                         If COMEDIT= LECTURA Then ' 15-05-2026 SOLO PARA LECTURA EN EDIICON HARIA CANCELAR
                              resultado=0
                              resultado= BuscarNota (1,lcurpos, lnotacur, 1) ' +-20 ticks
                              ' el resultado puede ser 0 para onoff=1 para final de nota tambien
                         End If
                         If resultado =0  Then  'ENCONTRO LA NOTA o su final importa para pasoZona1
                              pasox=lcurpos +posishow
                              pasoNota=pasox
                              
                              ' no interesa un sonido exacto de la nota con patch ni duracion solo es una notificacion
                              ' que se selecciono una nota en su posicion exacta
                              Dim k1 As Integer
                              k1=CInt(pmTk(0).portout)
                              checkport=CheckPortout(k1)
                              If checkport=0 Then
                                   noteon(cubyte(PianoNota),80,pmTk(0).canalsalida,k1,1,1)
                                   duracion(Timer, 1.0 ) '  un seg
                                   noteoff(cubyte(PianoNota),40,pmTk(0).canalsalida,k1,1,1)
                              End If
                         Else
                              If resultado > 0 Then  ' no se encontro nota pero se registra pasoZona1 sin nota
                                   pasoNota=0 ' NO SE CLICKEO SOBRE UNA NOTA O NO LA ENCONTRO
                                   pasox=lcurpos +posishow
                              End If
                         End If
                         '-------------
                         'print #1,"pasoy nsE=",pasoy
                         If trasponer=1 Then '03-02-2022 sin grupo
                              correcciondeNotas(Roll)
                         End If
                         If pasoZona1 = 0 Then  ' selecion 1er posicion de la zona
                              pasoZona1=  pasox ' pos de la 1er ventana m lugar lejos de una nota
                         pasozona1y=pasoy
                              Print #1,"1--pasoZona1 ",pasoZona1
                              If pasoZona1 < 1 Then ''14-05-2026
                                   pasoZona1= 1
                                   Print #1,"2--pasoZona1 ",pasoZona1
                              End If
                              If ACENTO < 0 Then '' SE ESTA AJSUTANDO UN ACENTO MAUAL
                                 Select Case ACENTO
                                     Case -1
                                         ACENTO  = Vfuerte
                                     Case -2
                                         ACENTO  = Vsemifuerte
                                     Case -3
                                        ACENTO  = Vdebil
                                 End Select
                                 For in1 As Integer =NA To NB
                                     If  Roll.trk(pasoZona1, in1).dur > 0 Then 
                                        Roll.trk(pasoZona1, in1).vol = ACENTO
                                     EndIf
                                 Next in1
' debo colocar el acento en todos los instrumentos o solo el actual???                                  
                                 compas(pasoZona1).Posi=ACENTO 
                                 compas(pasoZona1).nro =0
                                 ACENTO=SI
                                  
                             EndIf
                              pasoZona1Old=pasoZona1
                              Print #1,"3 SALIMOS pasoZona1= ";pasoZona1;" pasoNota=";pasoNota
                              Sleep 200 :Exit Do
                         End If
                         
                         If pasoZona1 > 0 And pasox > pasoZona1  Then ' posicion 2 de la zona INTERVALO > 0
                              pasoZona2 = pasox ' tratamos de no perder el off1 si justo el off1 es limite de zona
                         pasozona2y= pasoy
                              Print #1, " pasoZona2 = pasox ";pasoZona2
                              ''ESTA NO ESTABA ANTES DIF. pasoNota=pasoy 'hay INTERVALO > 0 => MUEVE LA ZONA
                              ' determinar si la ultima nota de la secuencia entra en la zona y si es asi trasponer hasta maxpos
                              ' incluyendo el fin 182 ||, para ello vamos de derecha a izquierda buscando un off1 y un 182
                              If pasoZona2 > pmTk(ntk).MaxPos Then ''14-05-2026
                                   pasoZona2=pmTk(ntk).MaxPos
                              End If
                              Dim As Integer i1finsec,i1,jpt, jptfinsec, fin, i1182,jpt182
                              For jpt=Maxpos To pasoZona2 Step -1
                                   For i1=NB To NA-13
                                        If Roll.trk(jpt,i1).dur=182 Then
                                             i1182=i1
                                             jpt182=jpt
                                        End If
                                        
                                        If Roll.trk(jpt,i1).onoff=1 Then
                                             i1finsec=i1
                                             jptfinsec=jpt
                                        End If
                                   Next i1
                              Next jpt
                              'necesito cuanto dura la ultima nota pufff
                              If jpt182 > 0 And jpt182 > pasoZona2  And  jptfinsec + 20 > jpt182 And jptfinsec > pasozona2 Then
                                   ' estamos en el  caso,  jptfinsec + 6 daria la posicin del 182, con 20 la debe superar
                                   ' cambiar pasozona2 para que incluya el 182
                                   pasoZona2=jpt182+font/2 ' el largo en pizxels de la figura || debemos saberla y tomar la mitad
                                   'podria ser font/2
                              End If
                              ' si no hay 182 no tien sentido el programa deberia corregir ya gregar el 182 tal vez en la carga
                              ' del archivo 11-02-2026 VER
                              pasoNota=0 ''ESTA LA BORRE EN NUEVA VERSION
                              Print #1,"B SALIMOS pasoZona2=",pasoZona2;" pasoNota=";pasoNota
                              Exit Do
                         End If
                         If pasoZona1=pasoZona2 And pasoNota<>pasoy Then
                              pasoNota=nsE
                              '' print #1,"C SALIMOS pasoNota=",pasoNota
                              Exit Do
                         End If
                         '' SOLO MOVERIA UN ACORDE CON INTERVALO=0 O ZONA=0 O PASOZONA1=PASOZONA2
                         ' If pasoZona1=pasoZona2 And pasoNota<>pasoy Then ''NO TIENE SENTIDO
                         '    pasoNota=nsE ''mueve solo nota???
                         '    print #1,"C SALIMOS pasoNota=",pasoNota
                         '    Exit Do
                         ' Else  12-02-2026 creo que no va kokito
                         '    pasoNota=0  12-02-2026
                         ' EndIf
                         If DUR=1  Then ''MOVMOS SOLO LA LINEA HORICONTAL NB=NA=nse o  notacur
                            ''usaremos lnotacur para pasoY1 y pasoY2
                            pasoY1=lnotacur
                            pasoY2=lnotacur
                         Else '' agregar mas lineas se hara despues si es necesario por ahora mover solo un linea
                            pasoY1=0
                            pasoY2=0
                         EndIf
                         
                    End If
               If comando  >"" And MultiKey (SC_ALT)  Then '' LO MOVIMOS INTERFIERE OARECE CON ALT-O
                    Select Case UCase(comando) ' muchos comandos posibles...
                    Case "GEN"
                         CTRL1063 ()
                         comando=""
                    End Select
               End If

'' DETECTAR EL ALTO VERTICAL A MOVER DE MODO QUE QUEDA UN CUADRADO O CAJA A MOVER SI PASOZONAS ESTAN AJUSTADAS
'' POR VERSE POR AHORA TOMREMOS A DUR INDICADOR DE LA CANTIDAD DE LINE E NESPECIALSI DUR=1 SE MUEVE SOLO ESA LINEA
                    'If MultiKey(SC_ALT) And MouseButtons= 1 And (pasoY1 = 0 or pasoY2 =0) Then
                    '   menuNew=MENU_INICIAL
                    '   If pasoY1 > 0 And pasoY2 > 0 Then
                    '          Exit Do
                    '     End If'
                    'EndIf
                    
                    ''----------------------------------------------------------------------
                    '         <==== MENU BORRAR INSERTAR MODIFICAR ================>
                    ' savemousex=0 : savemousey=0 LO QUE HACE ES PERMITIR QUE EL MENU APARESCA EN OTRO LADO
                    ' DONDE SE CLICKEA, Y SI SON >0 DEJA QUE PERMANESCA VISUALMNETE
                    ' HASTA EL PROXIMO CLICK IZQUIERDO, POR ESO SE PASAN A CERO SOLO EN EL ULTIMO CLICK
                    ' IZQUIERDO (2 o 1 segun la cantidad necesaria para ejecutar el comando)
                    '  MOMENTO EN EL QUE SE EJECUTA EL COMANDO Y SE VE EL CAMBIO.
                    '       ==== NOTAS O DURACIONES EXISTENTES ====
                    '******************************************************
                    ' MENU CONTEXTUAL O MOVER CURSOR A UNA POSICION
                    '******************************************************
                    If  COMEDIT<>LECTURA  Then
                         If  COMEDIT=MODIFICACION_INSERCION  Then
                              If MouseButtons And 1 Then
                                   notacur=nsE
                                   If curposClickDerecho=0 Then
                                        curpos=Int((mousex- gap1 )/anchofig) ' no lo toma 27-07-2025
                                   Else
                                        curpos=curposClickDerecho '268-09-2025 wwwkkk
                                   End If
                                   indicePos = curpos + posishow '27-07-2025
                                   
                                   If curposOld=0 Then  '''   VER JMG ==>>>>
                                        curposOld = curpos
                                   Else
                                        '''   curpos=curposOld ' '2.3 de ayuda corregido 27-07-2025
                                   End If
                                   '  Print #1," 0) Primer click izq curpos curposOld "; curpos, curposOld
                                   If RollDur >0 And (COMEDIT=SOLO_MODIFICACION  Or COMEDIT=MODIFICACION_INSERCION) Then
                                        DUR=RollDur
                                   End If
                                   OCTAVAFIJA=octavaEdicion
                              End If
                         Else   'ENTRADA_NOTAS
                              octavaEdicion = EstoyEnOctava
                              
                         End If
                         cierroedit=0
                         '---- MENU INSERCIONES NOTAS CON MENU DE MOUSE --no funca
                         If COMEDIT=MODIFICACION_INSERCION Or COMEDIT=ENTRADA_NOTAS Or COMEDIT=SOLO_MODIFICACION Then
                              If  MultiKey(SC_CONTROL) And (MouseButtons And 2)  Then
                                   ' trae un menu contextual solo con ctrl-M  previo <==== menu borrar insertar modificar
                                   ' ESTADO:CALL MENU COMANDO
                                   ' aparece en ctrl-n tambien
                                   ArmarMenuModif=TRUE
                                   SeleccionarNuevaNota=FALSE
                                   menuMouse = 0
                                   nroClick=DesplegarMenuModifClickDerecho
                                   curposOld=curpos ' GUARDO LA POSICION DEL CURSOR DE LA NOTA DONDE SE DESPLEGO EL MENU
                                   COMEDIT=MODIFICACION_INSERCION
                                   GrabarPenta=0
                                   naco=0:naco2=0
                                   '  print #1, "------------------------------------------------------------"
                                   '  Print  #1,"(1) MultiKey(SC_CONTROL) And (MouseButtons And 2) And COMEDIT<>LECTURA"
                                   '  print #1, "sc_CONTROL + MB2 + CE=TRUE <= ESTADO:CALL MENU COMANDO"
                                   '  Print  #1, " ArmarMenuModif=TRUE"
                                   '  Print  #1," SeleccionarNuevaNota=FALSE"
                                   '  Print  #1," menuMouse = 0"
                                   '  Print  #1," nroClick=DesplegarMenuModifClickDerecho  "
                                   
                                   '  print #1,"0) inicio ,posicion curpos MaxPos,posn ", posicion, curpos, MaxPos,posn
                                   
                                   
                                   Exit Do
                              End If
                              
                              If  SeleccionarNuevaNota=FALSE And ArmarMenuModif=TRUE Then 'ESTADO: seleccionar comando
                                   If (mouseButtons And 1 )  And nroClick = DesplegarMenuModifClickDerecho  Then
                                        ArmarMenuModif=FALSE
                                        menumouse=0
                                        posinterna=0
                                        COMEDIT=MODIFICACION_INSERCION 'CTRL-M
                                        ' print #1, "------------------------------------------------------------"
                                        ' Print  #1,"(2) (mouseButtons And 1 ) And ArmarMenuModif=TRUE And nroClick = DesplegarMenuModifClickDerecho And COMEDIT=TRUE "
                                        ' Print  #1,  "And SeleccionarNuevaNota=FALSE "
                                        ' Print  #1,"ESTADO: seleccionar comando "
                                        ' Print  #1," ArmarMenuModif=FALSE"
                                        ' Print  #1," menumouse=0"
                                        ' Print  #1," posinterna=0"
                                        ' print #1,"posicion curpos MaxPos,posn ", posicion, curpos, MaxPos,posn
                                        
                                        ' Necesitamos mostrar el menu todavia  savemousex=0 : savemousey=0
                                        'seleccionamos verticalmente ,,,,
                                        nroClick=SeleccionarComandoClickIzquierdo
                                        If (mousey >= usamousey -120) And  (mousey <= usamousey -100) Then
                                             modifmouse=1 'borrar =1
                                             notacur=nsE
                                             curpos=Int((mousex- gap1 )/anchofig)
                                             Exit Do
                                        End If
                                        If (mousey >= usamousey -100) And  (mousey <= usamousey -70) Then
                                             modifmouse=2 'INSERTAR
                                             Exit Do
                                        End If
                                        If (mousey >= usamousey -70) And  (mousey <= usamousey -40) Then
                                             modifmouse=3 'FIN INSERTAR
                                             Exit Do
                                        End If
                                        If (mousey >= usamousey -40) And  (mousey <= usamousey -10) Then
                                             modifmouse=4 'CAMBIADUR=1 modificar
                                             notacur=nsE
                                             curpos=Int((mousex- gap1 )/anchofig)
                                             Exit Do
                                        End If
                                        
                                        
                                   End If
                              End If
                              ' <===========   MODIFICACIONES INSERCION
                              ' por ahora insercion con mouse funciona igual que con keys
                              ' pero la duracion entra por teclado no se porque no toma la de mouse.
                              ' luego de la 1er insercion con solo click izquierdo repito otra insercion
                              ' en linea horizontal si quiero otra duracion debere elegir otra con teclado
                              ' el cursor seguira al click izq por el calculo de cursor en este comando
                              ' finalmente se usa la tecla END para finalizar todas las inserciones.
                              ' debere agregr un nuevo comando END para hacerlo con el mouse....
                              If   ArmarMenuModif=FALSE Then
                                   If (mouseButtons And 1 )  And nroClick=SeleccionarComandoClickIzquierdo  Then
                                        savemousex=0 : savemousey=0 '
                                        ' ESTADO: PREPARA COMANDO
                                        ' Print #1, "------------------------------------------------------------"
                                        ' Print #1, "(3) (mouseButtons And 1 ) and ArmarMenuModif=FALSE And nroClick=SeleccionarComandoClickIzquierdo  And COMEDIT=TRUE "
                                        ' Print #1, " ESTADO: PREPARA COMANDO"
                                        notacur=nsE
                                        curpos= Int((mousex - gap1)/anchofig)
                                        posishow= curpos  + 1 ' NO CAUSA EL +1 EN MODIF MOUSE 03-03-21-15:10
                                        ' Print #1, " savemousex=0 : savemousey=0 ' JMG NUEVA"
                                        ' Print #1, " notacur=nsE"
                                        ' Print #1,"curpos= Int((mousex - 81)/20)"
                                        ' Print #1," posishow= curpos + 1"
                                        ' Print #1,"posicion curpos MaxPos,posn ", posicion, curpos, MaxPos,posn
                                        
                                        If modifmouse=1 Then  ' anda ok 27 02 2021
                                             BORRAR=1
                                             SeleccionarNuevaNota=TRUE
                                             Exit Do
                                        End If
                                        If modifmouse=2 And insert= 0 Then
                                             INSERT=1
                                             indaux=0
                                             '           print #1,">>>SC_INSERT ajust STARTINSERT ", StartInsert
                                             If indaux=0 Then ' no haria falta todas las demas inserciones se deben
                                                  'hacer con I no volver a repetir SC_INSERT sino se pulso SC_END
                                                  StartInsert = posicion + curpos  ' guardo sin modificar el comienzo xxx ok
                                             End If
                                             '          print #1,">>>SC_INSERT  despues ajuste STARTINSERT ", StartInsert
                                             ''''Erase (RollAux.trk) ' borro lo que habia en el auxiliar
                                             
                                             ReDim (RollAux.trk) (1 To CantTicks, NB To NA )
                                             
                                             '''Erase (notasInsertadas)
                                             ReDim notasInsertadas (1 To 1500)
                                             notins=0
                                             '          print #1, ">>>SC_INSERT insert indaux borro RollAux.trk: ",insert,indaux
                                             'sigue el proceso en RollSub->sub cursor
                                             ' nroclick=0
                                             Exit Do
                                        End If
                                        If modifmouse=2 And insert=1 Then
                                             insert=2
                                        End If
                                        If modifmouse=3  Then
                                             If COMEDIT=MODIFICACION_INSERCION Then ' solo vlido con Ctrl-M
                                                  insert=3
                                                  moveresto ()
                                                  insert=0:indaux=0
                                             End If
                                             nroClick=0 ' no permite entrar mas por insercion
                                             modifmouse=0
                                             SeleccionarNuevaNota=TRUE
                                             ' acomoda los compases  <======= organiza Compases
                                             RecalCompas(ritmo) ' organizaCompases() repueto 07-12-2025
                                             ' fin compases
                                        End If
                                        If modifmouse=4 Then ' modificar
                                             cambiadur=1
                                             curpos=Int((mousex- gap1 )/anchofig)
                                             notacur=nsE
                                             SeleccionarNuevaNota=TRUE
                                             Exit Do
                                        End If
                                   End If
                              End If
                              ''
                              '                     <=== INICIO  O P I L F E W H
                              ' aca funciona mal toma la posicion del click izquierdo al elegir una duracion
                              ' y mueve el cursor no lo deberia mover !!!!
                              If (MouseButtons And 2)   Then ''<=== menu de duraciones para seleccionar con click
                                   ' el resto del code en CreaPenta(), para toda edicion las duraciones 1 a 8 en letras
                                   SeleccionarNuevaNota=TRUE 'ESTADO: CALL MENU DURACIONES O CTRL-M
                                   ArmarMenuModif =FALSE
                                   savemousex=0 : savemousey=0 ''ACA NO ¿?
                                   VolverEntradaDatos=FALSE
                                   menuMouse = 0
                                   
                                   nroClick=DesplegarMenuModifClickDerecho
                                   '   Print #1, "------------------------------------------------------------"
                                   '   Print #1,"(MouseButtons And 2) and COMEDIT<>LECTURA"
                                   '    Print  #1,"(4) ESTADO: CALL MENU DURACIONES O CTRL-M"
                                   '   Print  #1," SeleccionarNuevaNota=TRUE "
                                   '   Print  #1," ArmarMenuModif =FALSE"
                                   '   Print  #1," savemousex=0 : savemousey=0 "
                                   '   Print  #1,"  VolverEntradaDatos=FALSE"
                                   '   Print  #1,"  menuMouse = 0"
                                   '   Print  #1,"  DUR=0"
                                   '   Print  #1,"  nroClick=DesplegarMenuModifClickDerecho "
                                   '  Print  #1,"COMEDIT<>LECTURA "
                                   ''  Print #1,"4 posicion curpos MaxPos,posn ", posicion, curpos, MaxPos,posn
                                   ' esto mueve el cursor conde se abrira el menu grafico esta bien.,..
                                   curpos=Int((mousex- gap1 )/anchofig) '01-07-2021
                                   curposClickDErecho=curpos
                                   curposold = curpos
                                   Print #2," 2) 2do click izq curpos curposOld "; curpos, curposOld
                                   notacur=nsE
                                   ' 15-09-2021 no se puede dar ctrl-m mas alla de Maxpos, no sepuede modifar algo
                                   ' que no existe o si deberia???
                                   ' esto es necesario si no agrego las 500 posiciones al cargar el archivo
                                   ' peo como le agregue posiciones el vector es mas grande que lo cargado
                                   ' ergo esto no es necesario fue un error sacar las posicioens agregadas
                                   ' en al carga siemrep tender mas en las edicion
                                   'If curpos > Maxpos -2 Or posicion +  curpos > MAxPos -2 Then
                                   '   nroClick=0
                                   '   cursorVert = 0   ' JMG ERROR 24-09-2021
                                   '   cursorHori = 0
                                   '   mousex=(Maxpos -2 )*anchofig + gap1
                                   ''   print #1,"mousex ",mousex
                                   '   print #1,"LINEA 2784 TE CAMBIEN MOUSEX ",mousex
                                   '   '''savemousex=mousex '''ESTO NO SE PORQU ELO PUSE SACANDO
                                   '   SeleccionarNuevaNota=FALSE
                                   'EndIf
                                   
                                   Exit Do
                              End If
                              
                              ' YA VUELVE OK
                              '******************************************************************************
                              '>>>>>>>>> EJECUCION COMANDOS MENU GRAFICO COMEDIT=MODIFICACION_INSERCION<<<<<<<
                              '*******************************************************************************
                              ' SEPULSO CTRL-P Y  CON ESTO SE VUELVE ,,FIX CON COMEDIT<>LECTURA SE PUEDE USAR CON CTRL-M Y ENTRADA_NOTAS. (CTRL-N NO LO USO NO SE SI PONERLO)
                              If  ArmarMenuModif=FALSE Then
                                   If (mouseButtons And 1 ) And  COMEDIT<>LECTURA  And modifmouse <> 3 Then ' ESTADO: SELECCIONA VolverEntradaDatos CTRL-P
                                        'Print #1, "------------------------------------------------------------"
                                        'Print  #1,"(5) MB1  And AModif=FALSE And CE=TRUE  And CVert = 1 "
                                        'Print  #1,"5->ESTADO: SELECCIONA VolverEntradaDatos CTRL-P"
                                        'Print  #1,"  VolverEntradaDatos=TRUE"
                                        'Print #1,"posicion curpos MaxPos,posn ", posicion, curpos, MaxPos,posn
                                        ' LA VolverEntradaDatos ES UN SOLO PASO A ENTRADA_DATOS
                                        VolverEntradaDatos=TRUE
                                        If mousey <= usamousey -40  And mousey >= usamousey -60 Then
                                             If mousex >= usamousex -64 And mousex<= usamousex +86 Then
                                                  COMEDIT=ENTRADA_NOTAS: agregarNota=AGREGAR:  menuMouse = 0
                                                  ArmarMenuModif=FALSE
                                                  savemousex=0 : savemousey=0
                                                  nroClick=0
                                                  modifmouse=0
                                                  nota=0 ' jmg 03-03-21 22:28 sino le sumaba 1 a Posicion
                                                  ' y trataba de insertarla.....como nota nueva
                                                  ' Print  #1,"5-> ctrl-p=> cursorVert = 0: cursorHori = 0: agregarNota=0:  menuMouse = 0"
                                                  ' Print  #1,"5-> ArmarMenuModif=FALSE    savemousex=0 : savemousey=0  nroClick=0"
                                                  
                                                  Exit Do
                                             End If
                                        End If
                                   End If
                              End If
                              If ArmarMenuModif=FALSE And SeleccionarNuevaNota=TRUE Then ' ESTADO : SELECCIONA DURACION O CTRL-M o CTRL-P
                                   If (mouseButtons And 1 )  And nroClick = DesplegarMenuModifClickDerecho  Then
                                        SeleccionarNuevaNota=FALSE
                                        savemousex=0 : savemousey=0
                                        menuMouse = 0
                                        ' Print #1, "------------------------------------------------------------"
                                        ' Print  #1,"(6) (mouseButtons And 1 ) And SeleccionarNuevaNota=TRUE And nroClick = DesplegarMenuModifClickDerecho And COMEDIT<>LECTURA "
                                        ' Print   #1," 6->And ArmarMenuModif=FALSE Then ' ESTADO : SELECCIONA DURACION O CTRL-M"
                                        ' Print  #1,"(6)MB1  +d ANN=TRUE + NClick = 1 + CE=TRUE + ArmarMenuModif=FALSE"
                                        ' Print  #1,"(6)ESTADO : SELECCIONA DURACION O CTRL-M , nroClick ", nroClick
                                        ' Print  #1," 6 out-> SeleccionarNuevaNota=FALSE"
                                        ' Print  #1,"  savemousex=0 : savemousey=0"
                                        ' Print  #1,"  menuMouse = 0"
                                        '     Print #1,"1 posicion curpos curposold MaxPos,posn ", posicion, curpos, curposold, MaxPos,posn
                                        
                                        ' ACA SERA LA ENTRADA POR MOUSE, DUR SALDRÁ DE LA ELECCION DEL MENU DE DURACION
                                        ' QUE APARECE CON CLICK DERCHO UBICAMOS LA POSICION RELATIVA Y OBTENEMOS LA DURACION
                                        ' EN EL 1ER CLICK IZQUIERDO, EN EL 2DO CLICK IZQUIERDO ENVIAMOS NOTA Y DURACION
                                        ' determinmos duracion clickeada o seleccionada graficamente
                                        nroClick=ObtenerDuracion1erClickIzquierdo
                                        If mousey >= usamousey +30  And mousey <= usamousey + 44 Then 'CTRL-M
                                             If mousex >= usamousex -55 And mousex<= usamousex +102 Then
                                                  ' ESTADO:SELECCION  CTRL-M
                                                  '    Print #1,"mmmmmm MOUSEY ";mousey, "usamousey ";usamousey
                                                  COMEDIT=MODIFICACION_INSERCION : modifmouse=3
                                                  agregarNota=AGREGAR:  menuMouse = 0
                                                  ''  ArmarMenuModif=TRUE jmg elmenu no debe aparecer hasta dar ctrl-click derecho
                                                  '  Print #1,"6 ctrl-M ->COMEDIT=MODIFICACION_INSERCION : agregarNota=0:  menuMouse = 0 "
                                                  '  Print #1,"6-> ArmarMenuModif=TRUE"
                                                  Exit Do
                                             End If
                                        End If
                                        '   Print #1,"ppppp MOUSEY ";mousey, "usamousey ";usamousey
                                        If mousey <= usamousey -30  And mousey >= usamousey - 60 Then 'CTRL-P
                                             If mousex >= usamousex -55 And mousex<= usamousex +102 Then
                                                  ' ESTADO:SELECCION  CTRL-P
                                                  COMEDIT=ENTRADA_NOTAS : modifmouse=0
                                                  agregarNota=AGREGAR:  menuMouse = 0
                                                  cierroedit= 0
                                                  trasponer=0
                                                  nota=0
                                                  DUR=0
                                                  lockip=2
                                                  
                                                  ''  ArmarMenuModif=TRUE jmg elmenu no debe aparecer hasta dar ctrl-click derecho
                                                  '  Print #1,"6A ctrl-P ->COMEDIT=ENTRADA_DATOS : agregarNota=0:  menuMouse = 0 "
                                                  '  Print #1,"6A-> ArmarMenuModif=TRUE"
                                                  Exit Do
                                             End If
                                        End If
                                        
                                        If mousex >= usamousex -100 And  mousex <= usamousex -80 Then ' O en -90
                                             DUR=1
                                        End If
                                        If mousex >= usamousex -70 And  mousex <= usamousex -50 Then ' P en -60
                                             DUR=2
                                        End If
                                        If mousex >= usamousex -40 And  mousex <= usamousex -20 Then ' I en -30
                                             DUR=3
                                        End If
                                        If mousex >= usamousex -10 And  mousex <= usamousex +10 Then ' L en 0
                                             DUR=4
                                        End If
                                        If mousex >= usamousex +20 And  mousex <= usamousex +40 Then ' F en +30
                                             DUR=5
                                        End If
                                        If mousex >= usamousex +50 And  mousex <= usamousex +70 Then ' E en +60
                                             DUR=6
                                        End If
                                        If mousex >= usamousex +80 And  mousex <= usamousex +100 Then ' W en +90
                                             DUR=7
                                        End If
                                        If mousex >= usamousex +110 And  mousex <= usamousex +130 Then ' H en +120
                                             DUR=8
                                        End If
                                        curpos=curposClickDErecho ' REPONEMOS EL CURPOS AL DE LA NOTA A MODIFICAR
                                        
                                   End If
                                   curpos=curposClickDErecho
                              End If
                              
                              If SeleccionarNuevaNota=FALSE And ArmarMenuModif=FALSE Then
                                   If DUR > 0 And nsE > 0 And nroClick=ObtenerDuracion1erClickIzquierdo  And modifmouse<> 3 Then ' ESTADO INGRESA O MODIFICA 1ER NOTA
                                        nota=nsE   ''<== 1er nota ingresada para la duracion y nota elegida
                                        nroClick=0
                                        ' print #1, "------------------------------------------------------------"
                                        ' Print  #1," DUR > 0 And nsE > 0 And nroClick=DesplegarMenuModifClickDerecho And SeleccionarNuevaNota=FALSE and COMEDIT<>LECTURA "
                                        ' Print  #1," And ArmarMenuModif=FALSE "
                                        ' Print  #1," (7) ESTADO INGRESA O MODIFICA 1ER NOTA"
                                        ' Print  #1," 7-><== 1er nota ingresada para la duracion y nota elegida"
                                        ' Print  #1," 7->nota=nsE   ", nsE
                                        ' Print  #1," 7-> nroClick=0"
                                        Print #1,"2 posicion curpos MaxPos,posn ", posicion, curpos, MaxPos,posn
                                   End If
                              End If
                              '****************************************
                              ' COMMEDIT=ENTRADA_NOTAS CON CTRL+CLICK IZQ MOUSE
                              '************************************
                              If ArmarMenuModif=FALSE And SeleccionarNuevaNota=FALSE And octavaEdicion = estoyEnOctava Then
                                   '11-12-2021 uso Ctrl + click para ingresar notas con el mouse sino se ingresa por error
                                   ' facilmente durante el pasaje de edit a ctrl-m
                                   'LUGAR DONDE SE PODRIA REPETIR EL CAMBIO DE NOTA CON UNA DURACION PREVIA ---And MultiKey(SC_CONTROL) 22-12-2025
                                   ' funciona solo con un click no hace falta ctrl !!
                                   If (mouseButtons And 1) And (DUR > 0) And (nsE > 0) And modifmouse<> 3  And s11=0 Then
                                        ' Print #1, "------------------------------------------------------------"
                                        ' Print  #1,"(8) (mouseButtons And 1) And (DUR > 0) And (nsE > 0) And SeleccionarNuevaNota=FALSE "
                                        ' Print  #1,"(8)  And COMEDIT<>LECTURA And ArmarMenuModif=FALSE"
                                        s11=1
                                        Print #1,"3 posicion curpos MaxPos,posn ", posicion, curpos, MaxPos,posn
                                        Dim As Integer posdur= (mousex- gap1 )/anchofig + posishow '01-07-2021
                                        If curposClickDErecho > 0 Then
                                             curpos=curposClickDErecho '26-09-2025
                                        Else
                                             curpos =(mousex- gap1 )/anchofig ' 27-07-2025
                                        End If
                                        '''esto limita la entrada de datos solo al FINAL de la secuencia!!! si losaco podriamos entrar
                                        ''' en cualqueir parte en ENTRADA_NOTAS Y PONERLO COMO OPCION ENTRA NOTAS SIEMPRE AL FINAL
                                        ''' O TAMBIEN EN CUALQUUER PARTE DE LA SECUENCIA??? KOKITO 8=9 PARA BLOQEUAR FUNCIONARA?
                                        '''repite la nota varias veces, el click se hade en la nota en cualquier parte
                                        '' y la coloca siemrpe alfinal no hace falta limitar a dar clic kdespues del final
                                        '' solo queda que entre una y nadamas que una
                                        '' If posdur >= Maxpos - 1   Then  ' no permite entrar notas con click , antes de maxpos
                                        nota=nsE ' <=== ingresamos varias notas por mouse del mismo valor o duracion antes elegida
                                        ''  EndIf
                                        ' hasta que si vuelva a dar click derecho y aparesca de nuevo el menu de duraciones.
                                        ' ose cambie nel valor de duracin en entrada_notas
                                        Print  #1," nota=nsE ", nsE
                                        Exit Do
                                   End If
                                   
                                   If DUR=0 Then
                                        curpos =(mousex- gap1 )/anchofig ' 27-07-2025
                                   End If
                              End If
                              
                              If MultiKey (SC_ENTER) And copiar=0 Then
                                   copiar=1
                                   'Print #1,"ENPIEZA   COPIAR 1 ", copiar,Timer
                              End If
                              
                              If MultiKey (SC_ENTER) And copiar=2 Then
                                   'Print #1," SIGUE con COPIAR 2  "; copiar,Timer
                                   copiar=3
                                   'Print #1,"copiar es 3 ",copiar
                              End If
                         EndIf ' FINN COMEDIT=MODIFICACION_INSERCION
                    EndIf ' FIN <========COMEDIT<>LECTURA
                    ' menu contextual
                    
                    ' You'd have to get the thread id of the graphics window (GetWindowThreadProcessId),
                    ' set a WH_GETMESSAGE hook with that thread id and then process the command messages
                    ' in your hook function.
                    
                    
                    
                    
                    ' ====>>> HABILITAR UNA OCTAVA PARA EDICION CON EL MOUSE, ctrl-n no necesita habilitar
                    ' es para ingresar notas manualmente y ctrl-m , y tal  vez columna futuro
                    ' NO SERA IGUAL EL COLOR DE EDIT PARA INGRESO MANUAL AL FINAL QUE MODIFICACION
                    ' CON CTRL-M Y CON CTRL-N
                    'If GrabarPenta=0 Then ' volvemos a cambiar  de octqava pulsando elfinal para evitarerrores de cambio deoctava
                    ANCHO3div4=ANCHO*3/4 'KIKIKI NUEVA LINEA
                    estoyEnOctava  =1 + (PianoNota -12 + nsE)/13 ' NUEVA LINEA
                    If  mousex > ANCHO3div4 And COMEDIT<>LECTURA  Then ' 09-06-2021 para que nochoque con boton EDIT
                         ' ************************************************************
                         ' Ubicar el cursor y elegir una octava  ambas cosas 22-05-2025
                         ' ************************************************************
                         If  MouseButtons And 1 And COMEDIT<>LECTURA  Then ' 09-06-2021 para que nochoque con boton EDIT
                              octavaEdicion=estoyEnOctava
                         End If
                    End If
                    'EndIf
                    
                    
                    ' A PARTIR DE ACA FUNCIONA PARA AMBAS CONDICIONES? PERO LO ESTOY USANDO EN FALSE
                    ' REVISAR...24-01-2022
                    
                    
                    ' If MultiKey(SC_ALT) And MouseButtons And 1 Then 'posiciona el cursor
                    '    ' habilito trasposicion de una sola nota, ejecuta solo con Ctrl-T previo y
                    '    ' las flechas up/down, habilitare dragado tambien 02-07-2021
                    ''    pasoNota=nsE
                    
                    '    indicePos=(mousex- gap1 )/anchofig + posishow
                    
                    '' grupo de notas seleccionadas poniendo un 13 en nota
                    '   Roll.trk(indicePos,NA-nR ).nota = 13 ' marcamos para mover
                    '
                    '   SelGrupoNota =1
                    '   ' el valor correcot lo repone la sub correcionnotas
                    '   ' luego puedo mover 1 sola nota o todas las marcadas con 13
                    '
                    ' EndIf
                    
                    If MultiKey(SC_M) And MouseButtons  And 1 And moverZona=0 Then  'mover Zona
                         ' usamos la seleccion de Zona y luego movemos la zona a una posicion dada
                         nota=0
                         indicePos=(mousex- gap1 )/anchofig + posishow
                         Print #1,"000000>>>> indicePos es posinueva en click+ M ",indicePos
                         moverZona=1 ' solo mueve 1 vez hasta el proximo pulsado de Q evita borrado
                         If pasozona1 =0 Then pasozona1=1 EndIf
                         Dim d1 As Integer
                         'variable  esEjecucion=0  y 1 quedo definida por si hay diferencias algun dia
                         moverZonaRoll(indicePos,Roll,pasozona1, d1)
                         ''' curpos=posishow-1 ' 26-10-2021 jmg
                         Exit Do
                    End If
                    
                    If copiarZona=0 And MouseButtons  And 1 And MultiKey(SC_C) And pasoZona1 > 0 And pasoZona2 >0   Then  'copiar  Zona
                         ' usamos la seleccion de Zona y luego movemos la zona a una posicion dada
                         ' LAS SELECION LA PODEMOS HACER CON CTRL+CLICK INEXACTA O NO JUSTO SOBRE LAS NOTAS
                         ' JUSTO SOBRE LAS NOTAS CON LSHIFT+ CLICK
                         ' LA POSICION EN DONDE COPAIR PUEDE SUER JUSTO ENCIMA DEL FINAL DE SECUENCIA ||
                         ' Y FUNCIONA BIEN,,, SOLO NO MUETRA EL OFF1 DE LA ULTIMA NOTA COPIADA DEL INTERVALO
                         Print #1,"entra a copiar DEBE HACERLO UNA SOLA VEZ"
                         nota=0
                         indicePos=(mousex- gap1 )/anchofig + posishow
                         
                         '  Print #1,"VA A COPIAR DESDE POSICION INDICEPOS ",indicePos
                         '  Print #1,"VA A COPIAR DESDE POSICION gap1 ",gap1
                         '  Print #1,"VA A COPIAR DESDE POSICION anchofig ",anchofig
                         '  Print #1,"VA A COPIAR DESDE POSICION POSishow ",posishow
                         '  Print #1,"VA A COPIAR DESDE POSICION mousex ",mousex
                         copiarZona=1 ' solo mueve 1 vez hasta el proximo pulsado de Q evita borrado
                         If numero=0  Then ''SERIA UNA SOLA COPIA
                              '  print #1,"entra a copiar numero 0"
                              Dim D1 As Integer
                              ' si me dan ganas hare de ambas una sola por ahora veo si andan bien
                              ' luego las integrare
                              'variable  esEjecucion=0  y 1 quedo definida por si hay diferencias algun dia
                              moverZonaRoll(indicePos,Roll,pasozona1, D1)
                         Else
                              '   print #1,"entra por Else numero > 0"
                              Dim As short lz=0,delta
                              delta = pasoZona2 - pasoZona1 + 1
                              ' si la secuencia es chica debo agrandarla jmg
                              '--- AUMENTO DE CAPACIDAD DEL VECTOR EN POSICIONES NECESARIAS
                              '  print #1,"DELTA ",delta
                              Dim As Integer nuevaspos
                              nuevaspos= indicePos + delta * numero 'puede ser mayor si hay off1 fuera de zona
                              Print #1,"NuevaPos,,", nuevaspos
                              Print #1,"copiarZona ",copiarZona
                              If MaxPos  < nuevaspos  Then
                                   If intentos=0 Then
                                        LLAMA_GRABAR_ROLL("RESPALDO",intentos)
                                   End If
                                   Print #1,"copiarZona ",copiarZona
                                   '''GrabarRoll() ''hacer un backup !!!
                                   Sleep 1000,1
                                   intentos=0
                                   ''    CantTicks= nuevaspos + 18000 ' incremento el tamaño en 1000 posiciones =1 min
                                   '      print #1,"incremento final de CantTick ", CantTicks
                                   ReDim Preserve (Roll.trk ) (1 To nuevaspos + 20,NB To NA)
                                   ReDim Preserve compas(1 To nuevaspos + 20)
                                   ReDim Preserve (RollAux.trk) (1 To nuevaspos + 20, NB To NA)
                                   ReDim Preserve (Track(ntk).trk)(1 To nuevaspos + 20,1 To lim3)
                                   Print #1,"Redim exitoso"
                                   
                              End If
                              Print #1,"va a copiar FOR lz,numero de veces ",numero
                              '---
                              Dim as Integer D1, veces=numero
                              
                              For lz = 1 To numero
                                   Print #1,lz;" )///EN FOR ANTES DE COPIAR copiarZona numero ",copiarZona,lz
                                   Print #1,lz;" ) indicePos, delta, Maxpos ",indicePos, delta, Maxpos
                                   ' si me dan ganas hare de ambas una sola por ahora veo si andan bien
                                   ' luego las integrare
                                   'variable  esEjecucion=0  y 1 quedo definida por si hay diferencias algun dia
                                   moverZonaRoll(indicePos,Roll,pasozona1, D1)
                                   
                                   Print #1,lz;" )\\\EN FOR DESPUES DE COPIAR copiarZona numero ",copiarZona,lz
                                   indicePos=MaxPos + 6
                                   posn=MaxPos-6
                              Next lz
                              copiarZona=0:numero=0:pasoZona1=0:pasoZona2=0
                         End If
                         Exit Do
                    End If
                    
                    
                    '  =========================================================================
                    ' <========= ABRIR NOTAS O FRACCIONAR EN DURACIONES MAS PEQUEÑAS ============>
                    '  =========================================================================
                    If MultiKey(SC_Z)  And MouseButtons And 1 Then ''''MousePress = 1 Then
                         indicePos=(mousex- gap1 )/anchofig + posishow
                         Rolldur=CInt(Roll.trk(indicePos,(12-nsE +(estoyEnOctava -1) * 13)).dur)
                         pasozona1=0: pasoZona2=0
                         ' ARMADUR USA MOVE EL CUAL SETEA LAS PASOZONA NECESARIAS
                         ' ya funciona ok con DUR
                         '    Print #1,"SC_Z indicePos ,Rolldur ",indicePos,Rolldur
                         ArmarDurFrac()
                         ' Print #1," TipoFrac ",TipoFrac
                         Select Case TipoFrac
                         Case "igualdur" ' dando click en la nota a cambiar y lo hara en las similares
                              '         Print #1," entra por igualdur"
                              FraccionarDur  Track(),Roll,indicePos, Rolldur,nR,ntk '1er verison
                         Case "tododur" ' dando click en la nota a cambiar y lo hara en todas agregando silencios
                              '      Print #1," entra por tododur"
                              FracTodoDur  Track(),Roll,indicePos, Rolldur,nR,ntk  ' 2da version
                         Case "autodur" ' automatico toma la entrada si no la hay toma la menor y mayor fracciona todas las notas
                              '   Print #1," entra por autodur"
                              '   Print #1,"indicePos, Rolldur, nR, ntk ",indicePos, Rolldur, nR, ntk
                              nR=0  ' solo se usa para separar los casos ahora, antes no servia hubo que eliminarlo
                              AutoFracTodoDur Track(),Roll,indicePos, Rolldur,nR,ntk  ' 3er version
                         End Select
                         ''    MousePress=0
                    End If
                    If MultiKey(SC_LSHIFT)  Then ' I4
                         cuart=1
                         Exit Do
                    End If
                    If MultiKey (SC_CAPSLOCK) Then ''RSHIFT no funciona 
                         doblepun = 1  ' doble puntillo I: 
                         Exit Do
                    End If
                    
               EndIf    '  ' <=== fin if mouseY > 50, delimitacion de area o superficie
               '  ' <=== fin if mouseY > 50, delimitacion de area o superficie
               '  ' <=== fin if mouseY > 50, delimitacion de area o superficie
               '  ' <=== fin if mouseY > 50, delimitacion de area o superficie
               
               ' ------------------------------------------------------------------
               If MouseButtons And 1  And cargacancion=NO_CARGAR_PUEDE_DIBUJAR Then
                    old_btn_press_time = new_btn_press_time
                    new_btn_press_time = Timer
                    If ((new_btn_press_time - old_btn_press_time) < dbl_click_time) Then
                         dobleclick=TRUE
                    Else
                         dobleclick=FALSE
                    End If
               End If
               
               
               '                     <===  FIN    O P I L F E W H
               
               ' ------------IPC sensado de comando fifo..
               
               Exit Do ' este exit do SE EJECUTA SIEMPRE hace que ande el menu!!!
               ' o sea  loopea una sola vez o tantas como exit do halla???!!
               
                 
               
          Loop 'do nro 2 1295, INCREIBLE SE EJECUTA UNA SOLA VEZ PERO SI LO SACO NO ANDA JA
          ''' HAY UN EXIT DO,DO PORA AHI ARRIBA DE BARRIDO PODRIA SER ESO
          ''

          '' -------------- FIN LOOP2 ------------
          While inkey <>"" :wend

          If fueradefoco=SI  And (play = NO) and (playb=NO) And (Cplay=NO) Then
               Sleep 5 ' ESTO HACE QUE LA CINTA CORRA SUAVE
          End If
          
     Loop 'do  nro 1 1182    FINMAIN1
     '''''While InKey <> "": Wend e come los ketstrikes aca no conviene
     'podria reemplazarse por REset(0) ???
     'Reset (0)

     Exit Sub
     
     
     
     fail:
     Dim errmsg As String
     Dim As Long er1 = Err()
     If  er1 > 0 Then
          Print #1,"-----------------err ROLLLOOP-----------------"
          errmsg = "ROOLLLOOP FAIL Error " & Err & _
          " in function " & *Erfn & _
          " on line " & Erl & " " & ProgError(er1)
          Print #1, errmsg & " " & posishow & " " & MaxPos & " " & NB &" " & NA
          Print #1, "estoyEnOctava ";estoyEnOctava  
          FileFlush (-1)
          Close
          End Err
     End If
     
     
     
     
End sub
'-------------------------------------------------------------------
Sub TABTAB ()
     Print #1,"INICIO DE  TABTAB"
     '''superposicion=0 '' limpia la superposicion si la hay
     'SACAMOS Or cargaCancion=CARGAR_NO_PUEDE_DIBUJAR LA CARGA TRACKA ROLL DE ACA NO LA NECESITAMOS
     If GrabarPenta=1 Then     'sale sin procesar
     Else
          ''SC_TAB USA NTK GLOBAL PERO AL CARGAR O COPIAR UNNU EVO TRACK SE NECESITA OTRO NOMBRE
          ' PARA APUNTAR A NTK ntkcarga por ejemplo
          cargaCancion=NO_CARGAR_PUEDE_DIBUJAR ' para que no entre mas luego de cargada la cancion
          
          s5=0  '11-06-2022
          Erase mel_undo, undo_acorde, undo_kant_intervalos
          mel_undo_k=0: ig=0:cnt_acor=0
          ROLLCARGADO = FALSE
          Print #1,"--TAB "
          nota=0
          dur=0
          If ntk=0 Then ntk=1
          maxpos=pmTk(ntk).maxpos ' ok individual
          Print #1,"TAB1- NTK,MAXPOS, pmtk(ntk).maxpos  clickpista ", ntk,maxpos,pmTK(ntk).maxpos, clickpista
          If clickpista=1 Then ''cancion
               Print #1,"no incrementea ntk"
               clickpista=0
               ntkTAB=ntk ' UN NTK QUE VIENE DEL CLICK EN UNAPISTA DE PISTAROLL
               nombre=titulosTk(ntk)
               Print #1,"TAB2- ntk, ntkTAB, nombre, POR CLICK PISTA ", ntk,ntkTAB, nombre
          Else
               If pulsotab=1 Then
                    If ntk=Tope  Then
                         ntk=0
                    End If
               End If
               If pulsotab=-1 Then
                    If ntk = 1 Then
                         ntk=Tope +1
                    End If
               End If
               ntk = ntk + pulsotab
               ntkTAB=ntk
               nombre= titulosTk(ntk)
               Print #1,"TAB3- Incrementa ntk, nombre ", ntk ,nombre
          End If
          
          If nombre > "" Then
               '    print #1,"--------------------------"
               '    print #1,"TAB 2-NTK nombre", ntk,nombre
               '    print #1,"TAB 3-NTK MAXPOS pmtk(ntk).maxpos  ", maxpos,pmTK(ntk).maxpos
               '    print #1,"--------------------------"
          End If
          If ntk > 32 Or ntk > tope Then
               ntk=1 ' el proximo tab  dara ntk=1 es como recien cargada
               Print #1,"TAB4- NTK=0 empieza el circulo,MAXPOS, pmtk(ntk).maxpos  ", ntk,maxpos,pmTK(ntk).maxpos
               Exit SUB
          End If
          If ntk < 1   Then
               ntk=Tope ' el proximo tab  dara ntk=1 es como recien cargada
               Print #1,"TAB4- NTK=0 empieza el circulo negativo ,MAXPOS, pmtk(ntk).maxpos  ", ntk,maxpos,pmTK(ntk).maxpos
               Exit SUB
          End If
          
          
          ' evita leer track vacios
          If nombre=""  Then ' evita revisar track vacios
               Do While nombre=""
                    ntk=ntk+pulsotab
                    If ntk > 32 Or ntk > tope Then
                         ntk=1
                         nombre= titulosTk(ntk)
                         Print #1,"TAB5 - NTK, pmtk(ntk).maxpos  ", ntk,pmTK(ntk).maxpos
                         Exit Do
                    End If
                    If ntk < 1  Then
                         ntk=Tope
                         nombre= titulosTk(ntk)
                         Print #1,"TAB5 - NTK, pmtk(ntk).maxpos  ", ntk,pmTK(ntk).maxpos
                         Exit Do
                    End If
                    
                    nombre= titulosTk(ntk)
               Loop
               ntkTAB=ntk  ' cuadnpo se borra un track se bora este?
          End If
          
          posicion=1 ' 14.-03-2022
          MaxPos=pmTk(ntk).MaxPos
          posn=pmTk(ntk).posn
          Print #1," TAB6 - POSN, NTK ", posn,ntk
          
          desde=pmTk(ntk).desde
          hasta=pmTk(ntk).hasta
          NB=pmTk(ntk).NB
          NA=pmTk(ntk).NA
          portout=pmTk(ntk).portout 'solo debe servir para play de pista
          notaold = CInt(pmTk(ntk).notaold)
          
          
          patchsal=pmTk(ntk).patch
          instru=CInt(patchsal)
          Globalpan=pmTk(ntk).pan
          Globaleco=pmTk(ntk).eco
          Globalcoro=pmTk(ntk).coro
          
          ' ajusto escala principal durante la conmutacion para cada track visualizado con TAB
          notaescala_num_ini=CInt(pmTk(ntk).notaescala) '13-01-2022
          tipoescala_num_ini= CInt(pmTk(ntk).tipoescala) '13-01-2022
          cadenaes_inicial="" '13-01-2022
          armarescala cadenaes_inicial,tipoescala_num_ini,notaescala_num_ini,alteracion,1 '13-01-2022
          ' todavia no probado, escala principal para TAB en cada track testeat 13-01-2022
          ' no he grabado las escalas auxiliares en lso Trackc todavia !! 13-01-2022 jjj
          ''     print #1,"TAB 5- MAXPOS final TAB " ,maxpos
          
          
          '
          Print #1," TABTAB LLAMA A TRACK"
          '   print #1, "TAB 6-NTK nombre", ntk,nombre
          '   print #1, "TAB 6-NTK ntk,MAXPOS, pmtk(ntk).maxpos  ", ntk, MaxPos,pmTK(ntk).maxpos
          ' copia track(NTK) a Roll VISUAL en memoria que no se usa en playcancion
          ' el segundo parametro es canal no se usa...lo saco o lo dejo?
          
          Tracks (ntk , 1,Roll) ' track , nro,  Canal, copia track a Roll en memoria
          '' da error igual aca no hace falta ->RecalCompas()
          'Print #1,"14-sleep ";Timer
          '    Print #1,"TAB 7- instancia, maspos ",instancia, maxpos
          ''If CANCIONCARGADA=TRUE And COMEDIT=ENTRADA_NOTAS Then ' 07-05-2026 , para poder editar desde eltamaño de esa pista
          '''posn=pmTk(ntk).MaxPos -6
          ''If posn < 2 Then posn=2 EndIf
          ''EndIf
          Print #1," TABTAB LLAMA A RECALCOMPAS  "
          '    If pmTk(ntk).MaxPos=MaxPosTope Then
          RecalCompas(ritmo) 'ERROR VISUAL SI SE SACA
          '    EndIf
          
          
     End If
     Print #1,"FIN TABTAB"
     
End Sub

'-------------------------------------------------------------------
Sub  RefacturarPista() 'automatico
     FileFlush (-1)
     Print #1,"13-sleep ";Timer
     Sleep 100
     'Print #1, "====> RefacturarPista() MaxPos " ; MaxPos
     FileFlush (-1)
     Dim  As Integer  j1, i1
     'indicePos=(mousex- gap1 )/anchofig + posishow
     For  j1 = 1 To  MaxPos  -2
          FileFlush (-1)
          For  i1=NB To NA
               ' Rolldur=CInt(Roll.trk(indicePos,(12-nsE +(estoyEnOctava -1) * 13)).dur)
               Rolldur=CInt(Roll.trk(j1,i1).dur)
               If  Rolldur = 0 Then
                    Continue  For
               Else
                    'Print #1," ===> Rolldur "; Rolldur
                    
               End If
               pasozona1=0: pasoZona2=0
               ' ARMADUR USA MOVE EL CUAL SETEA LAS PASOZONA NECESARIAS
               ' ya funciona ok con DUR
               '    Print #1,"SC_Z indicePos ,Rolldur ",indicePos,Rolldur
               
               ''''ArmarDurFrac()
               ''NumeroFrac=Rolldur
               numeroFrac=0
               'Print #1," NumeroFrac devuelto j1,i1  ", numeroFrac , j1,i1
               '     "autodur" ' automatico toma la entrada si no la hay toma la menor y mayor fracciona todas las notas
               '    Print #1," entra por autodur"
               Dim n1 As Integer
               n1=1
               '    Print #1,"j1, Rolldur, n1, ntk ", j1 , Rolldur, n1, ntk
               ''nR no se usa para nada eliminarlo .....de la siguiente rutina...
               ' adaptar la siguiente rutina esta echa para una columna y
               ' define un pasozona o algo asi debo hacer que dependa de
               ' un for y vaya tomando columna por columna buscando
               ' cada acorde desigual
               FileFlush (-1)
               AutoFracTodoDur Track(),Roll,j1, Rolldur,n1,ntk  ' 3er version
               Rolldur=0
          Next i1
     Next  j1
     
End Sub

'
' error
errorloopbas:

'Dim As Integer er1, ErrorNumber1, ErrorLine1
ErrorNumber1 = Err()
ErrorLine1 = Erl

If ErrorNumber1 > 1 And ContadorError < 101 Then
     
     Print #1,"------------------------------------"
     ContadorError=ContadorError+1
     Print #1,"ErrorLoop ContadorError ",ContadorError
     Print #1,"ErrorNumber1 ",ErrorNumber1
     If ProgError(ErrorNumber1) ="" Then
          Print #1,"progerror En MAIN,  on line ";ErrorLine1
     Else
          Print #1,"progerror ", ProgError(ErrorNumber1); " on line ";ErrorLine1
     End If
     Print #1,"Error Function: "; *Erfn()
     Print #1,"kply ",kply
     /'
     Print #1, "n ",posicion;" posishow "; posishow; " NroCol ";NroCol
     Print #1, "semitono "; nsE; " *po "; *po
     Print #1, "valor1 ",posicion; " valor2 "; 12- nsE  + (*po -1)* 13
     Print #1, "ubound 2 de Roll.trk ", UBound(Roll.trk, 2)
     Print #1, "lbound 2 de Roll.trk ", lBound(Roll.trk, 2)
     Print #1, "Roll.trk (n,11- nsE  + (*po-1) * 13 ).nota", Asc(Str(Roll.trk (posicion,12- nsE  + (*po -1)* 13 ).nota))
     Print #1,"Roll.trk (n,12- nsE  + (*po -1)* 13 ).dur ",  Asc(Str(Roll.trk (posicion,12- nsE  + (*po -1) * 13 ).dur))
     Print #1,"gap1 + ic * anchofig ",gap1 + ic * anchofig
     Print #1,"desde ";desde;" hasta ";hasta; "hasta-1 ";hasta-1; " *po ";*po
     Print #1, "nsE ";nsE; " nR ";nR; " PianoNota ";PianoNota
     Print #1, "mensaje, Ermn ", *Ermn, Ermn
     Print #1, "ubound 2 de Roll.trk ", UBound(Roll.trk, 2)
     print #1,"------------------------------------"
     '/
     
     Print #1,"RollLoop MODULO error number: " ; ErrorNumber1 ; " at line: " + Str( Erl )
     '
End If

