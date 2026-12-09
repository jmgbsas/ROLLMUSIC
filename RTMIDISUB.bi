On  Error GoTo errorrtmidi
#include once "win/mmsystem.bi"
'-------------------------
''Dim Shared As integer DurXTick (0 To 207) => {0, _  ' 0 cambiado a 1 9-05-2025
''384, 192, 96 , 48, 24, 12, 6,  3,  2, _      ' 1  9
''480, 240, 120, 60, 30, 15, 7,  4,  2, _     ' 10 18
''576, 288, 144, 72, 36, 18, 9,  4,  2,_      ' 19 27
''672, 336, 168, 84, 42, 21, 10, 5,  3, _     ' 28 36
''256, 128, 64 , 32, 16, 8 , 4 , 2 , 1, _     ' 37 45
''384, 192, 96 , 48, 24, 12, 6,  3,  2, _      ' 46 54
''480, 240, 120, 60, 30, 15, 7,  4,  2, _     ' 55 63
''576, 288, 144, 72, 36, 18, 9,  4,  2, _     ' 64 72
''672, 336, 168, 84, 42, 21, 10, 5,  3, _     ' 73 81
''256, 128, 64 , 32, 16, 8 , 4 , 2 , 1, _     ' 82 90
''384, 192, 96 , 48, 24, 12, 6,  3,  2, _      ' 91 99
''480, 240, 120, 60, 30, 15, 7,  4,  2, _     ' 100 108
''576, 288, 144, 72, 36, 18, 9,  4,  2, _     ' 109 117
''672, 336, 168, 84, 42, 21, 10, 5,  3, _     ' 118 126
''256, 128, 64 , 32, 16, 8 , 4 , 2 , 1, _     ' 127 135
''384, 192, 96 , 48, 24, 12, 6,  3,  2, _      ' 136 144
''480, 240, 120, 60, 30, 15, 7,  4,  2, _     ' 145 153
''576, 288, 144, 72, 36, 18, 9,  4,  2, _     ' 154 162
''672, 336, 168, 84, 42, 21, 10, 5,  3, _     ' 163 171
''256, 128, 64 , 32, 16, 8 , 4 , 2 , 1, _     ' 182 180 
''  0,   0,   0,  0,  0, 0 , 0 , 0 , 0, _     ' 181 189
''  0,   0,   0,  0,  0, 0 , 0 , 0 , 0, _     ' 190 198  CUATRILLO
'' 76,  38,  19,  0,  9, 0 , 0 , 0 , 0 }   ' 199 207 (76.8, 38.4, 19.2, 9.6, 4.8, 2.4) QUINTILLO
''HARA FALTA VARIOS GRUPOS DE 36, PARA CUATRILLOS, QUINTILLOS, SEISILLOS
''QUINTILLO 
'' 380 (+4), 190 (+2) , 95 (+1) ,45(+3)    ,20(+4) , 10(+2) , 5(+1)
'' 76*4+77 , 38*3+39*2, 19*4+20 ,9*3+10+11 ,2*4+3*5, 2*3+3*2, 3*1+2*2 
'--------------------------------------------------------------------
Sub llenar1erLineaGrupo(ByVal j1 As Integer)
Dim i1 As Integer

  DurXTick(j1+1)=PPQN*4 
  DurXTick(j1+2)=PPQN*2
  DurXTick(j1+3)=PPQN
  DurXTick(j1+4)=PPQN/2
  DurXTick(j1+5)=PPQN/4
  DurXTick(j1+6)=PPQN/8
  DurXTick(j1+7)=PPQN/16
  DurXTick(j1+8)=PPQN/32
  DurXTick(j1+9)=PPQN/64

End Sub

Sub llenarSigLineaGrupo (ByVal j1 As Integer, ByVal delta As float)
Dim As Integer i1
' siguiente grupo
 
  DurXTick(j1+1)=DurXTick(1) * delta
  DurXTick(j1+2)=DurXTick(2) * delta
  DurXTick(j1+3)=DurXTick(3) * delta
  DurXTick(j1+4)=DurXTick(4) * delta
  DurXTick(j1+5)=DurXTick(5) * delta
  DurXTick(j1+6)=DurXTick(6) * delta
  DurXTick(j1+7)=DurXTick(7) * delta
  DurXTick(j1+8)=DurXTick(8) * delta
  DurXTick(j1+9)=DurXTick(9) * delta

end Sub
'---------------------------------
Sub llenar4567tillo (ByVal j1 As Integer, ByVal delta As float)
  DurXTick(j1+1)=DurXTick(1) * delta
  DurXTick(j1+2)=DurXTick(2) * delta
  DurXTick(j1+3)=DurXTick(3) * delta
  DurXTick(j1+4)=DurXTick(4) * delta
  DurXTick(j1+5)=DurXTick(5) * delta
  DurXTick(j1+6)=DurXTick(6) * delta
  DurXTick(j1+7)=DurXTick(7) * delta
  DurXTick(j1+8)=DurXTick(8) * delta
  DurXTick(j1+9)=DurXTick(9) * delta


End Sub
Sub LlenarDurXTick()
'PPQN ES LOS TICKS PARA UNA NEGRA
' 1er grupo
'' no hace falta se sobreescribe y la linea 181 no se escribe nunca es 0 
''' -> Erase DurXTick
Dim As Integer i1, j1 
'For j1=1 To 225
'  i1=i1+1
'  Print #1, DurXTick(j1);" ";
'  If i1=9 Then
'    Print #1,
'    i1=0
'  EndIf
'Next j1
'Print #1,"--------------------------------------"
 'rmamos las 5 lineas del 1er grupo
llenar1erLineaGrupo (0)
llenarSigLineaGrupo ( 9, 1.25)
llenarSigLineaGrupo (18, 1.5)
llenarSigLineaGrupo (27, 1.75)
llenarSigLineaGrupo (36, 2/3)

'Copiamos los otros 3 bloques idénticos (46..180)    
  For j1 = 1 To 3  '' bloques de 45        
    For i1 = 1 To 45
       DurXTick(j1 * 45 + i1) = DurXTick(i1)
    Next i1    
  Next j1



llenar4567tillo (189, 1/4)
llenar4567tillo (198, 1/5)
llenar4567tillo (207, 1/6)
llenar4567tillo (216, 1/7)
'' verificacion tabla ppqn
i1=0
For j1=1 To 225
  i1=i1+1
  Print #1, DurXTick(j1);" ";
  If i1=9 Then
    Print #1,
    i1=0
  EndIf
Next j1


End Sub
'------------------------
Function BrowseCallback(ByVal hWnd As HWND, _
     ByVal uMsg As UINT, _
     ByVal lParam As LPARAM, _
     ByVal lpData As LPARAM) As Long
     
     Select Case uMsg
     Case BFFM_INITIALIZED
          SendMessage( hWnd, BFFM_SETSELECTION, -1, lpData )
          
     Case BFFM_SELCHANGED
          Dim As ZString * MAX_PATH sPath
          
          If SHGetPathFromIDList( Cast( LPCITEMIDLIST, lParam ), sPath) = 0 Then
               sPath = "Unknown"
          Else
               sPath = "PATH: " + sPath
          End If
          
          SendMessage( hWnd, BFFM_SETSTATUSTEXT, 0, CUInt( @sPath ) )
     End Select
     
     Function = 0
     
End Function

Function BrowseForFolder(ByVal hWnd As HWND, _
     ByVal Prompt As String, _
     ByVal Flags As Integer, _
     ByVal DefaultFolder As String) As String
     
     Dim bi         As BROWSEINFO
     Dim pidlReturn As LPITEMIDLIST
     Dim pidlStart  As LPITEMIDLIST
     Static sFolder As String
     
     CoInitialize( NULL )
     SHGetSpecialFolderLocation( NULL, CSIDL_DRIVES, @pidlStart )
     
     sFolder            = DefaultFolder
     
     With bi
          .pidlRoot   = pidlStart
          .hwndOwner  = hWnd
          .lpszTitle  = StrPtr(Prompt)
          .ulFlags    = Flags
          .lpfn       = @BrowseCallback
          .lParam          = CUInt( StrPtr( sFolder ) )
     End With
     
     pidlReturn = SHBrowseForFolder( @bi )
     
     CoTaskMemFree( pidlStart )
     
     If ( pidlReturn <> NULL ) Then
          Dim As ZString * MAX_PATH path
          SHGetPathFromIDList( pidlReturn, path )
          CoTaskMemFree( pidlReturn )
          Function = path
     Else
          Function = ""
     End If
     
     CoUninitialize( )
     
End Function


Sub sortaudio( col() As vec,cnt As Integer)
     
     Dim As Integer a1=0,i1=0,j1=0,indicefinal=0
     ' sort rapido por audio solo clasifico por audio 1 suena 2 no suena
     ' copio el vector solo indice y audio
     ' construyo mi indice clasificado pasoaudio
     For i1=1 To cnt
          If Col(i1).audio=1 Then
               a1=a1+1
               indiceaudio(a1)=i1
               indicefinal=a1
          End If
     Next i1
     a1=0
     For i1=1 To cnt
          If Col(i1).audio=2 Then
               a1=a1+1
               indiceaudio(indicefinal+a1)=i1
          End If
     Next i1
     For i1=1 To cnt
          Print #1, "indice, oreden por audio",i1, indiceaudio(i1)
     Next i1
     
     
End Sub
'-------------------------
Function CheckPortout(k1 As Integer) as Integer
   If InStr(*nombreOut(k1),"Microsoft")>0 And  PORT_MICROSOFT=0 Then
          CheckPortout=1
     Else
          If listoutAbierto( k1) = 0 Then
               If listoutCreado( k1)=0 Then
                    midiout(k1) = rtmidi_out_create_default ( )
                    listoutCreado( k1)=1
               End If
               open_port midiout(k1),k1, nombreOut(k1)
               listoutAbierto( k1) = 1
               Print #1,"abro ",*nombreOut(k1)
          Else
               Print #1,"pORT SALIDA YA ABIERTO "
          End If
          CheckPortout=0
     End If
     
End Function
'------------------------
Sub veoPasoCol( Col() As vec,cnt As Integer, cntold As Integer)
     Print #1,"Desarrollo pasoCol() sin todos los campos integer "
     Dim As Integer mayor,j
     mayor=cnt
     If cntold > cnt Then
          Print #1," cntold > cnt ",cntold,cnt
          Print #1," muestro el acorde anterior de mas notas, la actual es menor o una nota simple"
          mayor=cntold
     Else
          Print #1," cntold < cnt ",cntold,cnt
          Print #1," el acorde anterior tenia menos notas"
     End If
     If cntold = cnt Then
          Print #1," cntold = cnt ",cntold,cnt
          Print #1," el acorde anterior y el actual tienen = cant de notas"
     End If
     ' en lso old acumulo los valores actuales solo si estan en cero
     ' de otro modo se hacen 0 en OFF o se incrementan en ligaduras
     Print #1, "-----------------------------------"
     For j=1 To cnt  ''''mayor veo solo el actual no el anterior 21-02-2022
          Print #1," cnt ";j
          Print #1, "PasoCol(";j;")"
          Print #1, "tiempoFigura ";Col(j).tiempoFigura
          Print #1, "tiempoFiguraOld "; Col(j).tiempoFiguraOld
          Print #1, "DUR ";Col(j).DUR
          'print #1, "DURold "; pasoCol(j).DURold
          Print #1, "notapiano "; Col(j).notapiano
          'print #1, "notapianoOld "; pasoCol(j).notapianoOld
          Print #1, "liga ";Col(j).liga
          Print #1, "ligaold ";Col(j).ligaold
          Print #1, "audio ";Col(j).audio
          Print #1, "audioOld ";Col(j).audioOld
          Print #1, "i1 ";Col(j).i1
          Print #1, "i1old ";Col(j).i1old
          Print #1, "old_time ";Col(j).old_time
          Print #1, "old_timeold ";Col(j).old_timeold
          Print #1, "inst ";Col(j).inst
          Print #1, "-----------------------------------"
     Next j
     
End Sub
'
'MENSAJES DE VOZ
' Mensaje                                 Byte de Estado   Bytes de Datos
'                                                          VAL 1        VAL 2
'Nota Desactivada       Note Off           8nh              #Nota       Velo Off
'Nota Activada          Note On            9nh              #Nota       Velo On
'Presión Polifónica     Poly Pressure      Anh              #Nota       Valor
'Cambio por Controlador Control Change     Bnh              #Control    Valor
'Cambio de Programa     Program Change     Cnh              #Prg.       ---
'Postpulsación de Canal Channel Aftertouch Dnh              Valor       ---
'Inflexión de Tono      Pitch Bender       Enh              MSB         LSB
' n = Canal MIDI (en hex.: 0 - F)
Sub omnion( note As UByte, canal As UByte, portsal As UByte)
     ' canal 1
     ' 123 da note off para todas las notas solo hy qu eenvirlo a
     ' todoslos canales
     ' voy a tener que enviar el nro de canal que se usa en cada pista al tocarla...
     
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer
     'ESUN CONTROL CHANGE 176 Y VA HASTA EL 191
     If canal = 0 Then  ' 0xB0 = 11x16 = 176
          modo = 176 ' 0xB0 + 0 = 176 +0 = 176
     Else
          modo = 176 + canal
     End If
     message(1) = modo
     message(2) = 125 ' 123 all note off, 124 omni mode off, 125, omni mode on, 126 mono mode on, 127 poly mode on
     message(3) = 0
     
     leng=3
     result = send_message (midiout(portsal), pmsg, leng)
     Print #1,"EN NOTE OFF nota, RESULT", note, result
     
End Sub

Sub polyon( note As UByte, canal As UByte, portsal As UByte)
     ' canal 1
     ' 123 da note off para todas las notas solo hy qu eenvirlo a
     'todoslos canales
     ' voy a tener que enviar el nro de canal que se usa en cada pista al tocarla...
     
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer
     
     If canal = 0 Then  ' 0xB0 = 11x16 = 176
          modo = 176 ' 0xB0 + 0 = 176 +0 = 176
     Else
          modo = 176 + canal
     End If
     message(1) = modo
     message(2) = 127 ' 123 all note off, 124 omni mode off, 125, omni mode on, 126 mono mode on, 127 poly mode on
     message(3) = 0
     
     leng=3
     result = send_message (midiout(portsal), pmsg, leng)
     Print #1,"EN NOTE OFF nota, RESULT", note, result
     
End Sub


'
Sub noteoff(  note As UByte, vel As UByte,canal As UByte,portsal As UByte,i1 As Integer,NroEvento As Integer )
     ' canal 1
     ' 123 da note off para todas las notas solo hy qu eenvirlo a
     'todoslos canales
     ' voy a tener que enviar el nro de canal que se usa en cada pista al tocarla...
     ' PARAMETRO i1 lo deberia sacar 11-10-2024 jmgjmg
     ' 8nh
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer
     If canal = 0 Then  'canal 0 es canal 1
          modo = 128 '  80 en hexa  8nh
     Else
          modo = 128 + canal
     End If
     If velmidi > 0 Then
          vel=velmidi
     End If
     
     message(1) = modo
     message(2) = note ' 123 all note off, 124 omni mode off, 125, omni mode on, 126 mono mode on, 127 poly mode on
     message(3) = vel
     'note off es 8nh , n canal midi(0-f) o sea 80 en hexa es modo 128 canal 1
     ' canal 3 82 , 130  es igual a 128 +2  129 + canal !!!
     
     /'
     If canal = 0 Then  ' 0xB0 = 11x16 = 176
     modo = 176 ' 0xB0 + 0 = 176 +0 = 176
     Else
     modo = 176 + canal
     End If
     message(1) = modo
     message(2) = 123 ' 123 all note off, 124 omni mode off, 125, omni mode on, 126 mono mode on, 127 poly mode on
     message(3) = 0
     '/
     
     If MIDIFILEONOFF = HABILITAR Then 'habilito salida midi
          Dim As Double TiempoAcumNew
          Dim As Integer T1
          TiempoAcumNew= Timer - STARTMIDI
          T1 =  TiempoAcumNew * 1000 * tiempoPatron/60
          Dim cadenacanal As String = " off ch="+Trim(Str(canal+1))
          ''Print #1,"EN NOTE OFF nota, portsal ", note, portsal
          '''Print #1, "Not Cantmicroseg "; note, Cantmicroseg
          ' NOTE PLAY DURACION LO DICTAMINA EL OFF
          MidiDatos(i1).datos(NroEvento) = Str(T1) + cadenacanal + " n="+Str(note)+" v=0"
          
     End If
     
     
     
     leng=3
     result = send_message (midiout(portsal), pmsg, leng)
     'print #1,"EN NOTE OFF nota, portsal ", note, portsal
     
End Sub
Sub pedaloff( portsal As UByte)
     ' canal 1
     ' 123 da note off para todas las notas solo hy qu eenvirlo a
     ' todoslos canales NOFUNCIONA
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer
     modo = 67
     
     message(1) = modo
     message(2) = 0
     message(3) = 0
     leng=3
     result = send_message (midiout(portsal), pmsg, leng)
     
End Sub
Sub allSoundoff(canal As UByte, portsal As UByte )
     ' canal 1
     '1011 = 11 =B -> hexa Bn...11x16= 176
     ' 120 da sound off para todas las notas solo hy qu eenvirlo a
     ' todoslos canales 120 es canal 0 sera modo + canal
     ' habria que hacer un for 120,121,122,123 etc 120 + canal=modo
     ' manda off a todas las notas que todavi ano recibieron su off
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer
     modo = 176
     If canal = 0 Then  ' 0xB0 = 11x16 = 176
          modo = 176 ' 0xB0 + 0 = 176 +0 = 176
     Else
          modo = 176 + canal
     End If
     message(1) = modo
     message(2) = 120
     message(3) = 0
     leng=3
     result = send_message (midiout(portsal), pmsg, leng)
     
End Sub


Sub alloff(canal As UByte, portsal As UByte )
     ' canal 1 NO FUNCIONA contar desde 0 a 15?
     ' 123 da note off para todas las notas solo hy qu eenvirlo a
     ' todoslos canales
     ' 120 all sound off https://www.tweakheadz.com/midi_controllers.htm
     ' https://www.cs.cmu.edu/~music/cmsip/readings/MIDI%20tutorial%20for%20programmers.html
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer
     modo = 123
     '      MIDI.sendControlChange(123,0,c);
     'CC( 123, velosity 0, channel number)
     message(1) = modo
     message(2) = 0     'VALUE BYTE NO USADO 0
     message(3) = canal
     leng=3
     result = send_message (midiout(portsal), pmsg, leng)
     
End Sub
Sub ChangeProgram ( instru As UByte,  canal As UByte,portsal As UByte)
     'CAMBIO PATCH
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer ' canal 0 to 15 canal 0 es el 1
     If canal = 0 Then  ' 0xC0 = 12x16 = 192
          modo = 192 ' 0xC0 + 0 = 192 +0 = 192
     Else
          modo = 192 + canal
     End If
     ' funciona!!!! se manda al inicio PERO SOLO me funcioan con todas las octavas ver por que
     ''' p= @message(1) EN RTMIDIDEC.BI  UBYTE PTR
     message(1) = modo  'SEGUN EL CANAL EL MODO INDICA CHANGUE PATCH
     message(2) = instru ' EL PATCH ENVIADO COMO VALUE O DATA BYTE
     ' EL MESSAGE 3 NO SE USA EL PORTOUT NO DEPENDE DE ELLO
     leng=2
     'Print #1,"send_message midiout(portsal) , p, leng ",midiout(portsal) , p, leng
     'On Local Error GoTo  errorcp
     result = send_message (midiout(portsal) , pmsg, leng)
     'errorcp:
     'Dim n As Integer = Err
     '  Print #1,"error send_message change program",n
     
     'Print #1,"resultado de cambiar elpatch result patch", result, instru
     ' PARA PAN
     'PAN_CONTROLLER = 10
     'final int PAN_CONTROLLER = 10;
     '// Pan to Center:
     'channel.controlChange(PAN_CONTROLLER, 64);
     
     '// Pan hard left:
     'channel.controlChange(PAN_CONTROLLER, 0);
     
     '// Pan hard right:
     'channel.controlChange(PAN_CONTROLLER, 127);
     
     '// "Active stereo", Jimi-Hendrix-style
     '// sweep from almost-full left to almost-full right:
     'for (int position = 8; position < 127; position += 8) {
     '    channel.controlChange(PAN_CONTROLLER, position);
     '    try {
     '        Thread.sleep(500);
     '    } catch (InterruptedException e) {
     '    }
     '}
     
End Sub
Sub noteon     ( note As UByte, vel As UByte, canal As UByte, portsal As UByte,i1 As Integer, NroEvento As Integer )
     ' canal 1
     ' NOTE ON, 1001 XXXX, 9 X H, Nº de tecla o nota, Velocidad
     ' 90 = 9*16=144      binario 1001 0000
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer ' canal 0 to 15 canal 0 es el 1
     If canal = 0 Then
          modo = 144 ' 0x90 + 0 = 9x16+0=144 +0 = 144... HC0=90
     Else
          modo = 144 + canal
     End If
     If velmidi > 0 Then
          vel=velmidi
     End If
     message(1) = modo
     message(2) = note
     message(3) = vel
     leng=3
     
     result = send_message (midiout(portsal), pmsg, leng)
     ''Print #1,"EN NOTE ON nota, portsal ", note, portsal
     
     If MIDIFILEONOFF = HABILITAR Then  ' habilito escritura a midi
          
          Dim As Double TiempoAcumNew
          Dim As Integer T1
          TiempoAcumNew= Timer - STARTMIDI
          
          Dim cadenacanal As String = " on ch="+Trim(Str(canal+1))
          T1 =  TiempoAcumNew *  1000 * tiempoPatron/60
          
          
          
          '   If pasoCol(i1).audio = 1 Then
          MidiDatos(i1).datos(NroEvento)=Str(T1) + cadenacanal + " n="+Str(note)+" v="+Str(vel)
          
          
          
     End If
End Sub
'-------------------------------------
Sub Paneo (PAN As UByte,  canal As UByte,portsal As UByte)
     'u nmidi player https://www.majorgeeks.com/files/details/soundfont_midi_player.html
     'https://www.majorgeeks.com/ PARA DESCARGAR USAR GREEK
     'CAMBIO PANEO
     ''Controller parameter:   Par <ch> <con> <val> ????
     '' ej     0 Par ch=3 c=10 v=127  <--- al princpio
     ''    12010 Par ch=3 c=10 v=1  <--- en el medio
     ''    32010 Par ch=3 c=10 v=127
     ''PAN_CONTROLLER=10 podriamoas usar esta constante
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer ' canal 0 to 15 canal 0 es el 1
     If canal = 0 Then  '
          modo = 176 '  B0
     Else
          modo = 176 + canal
     End If
     ''https://coolsoft.altervista.org/en/forum/post/520
     'the same feature should be applied to MIDI controller
     ' 93 (sustain) and its SysEx: F0 43 10 4C 02 01 2C 40 F7
     '-----
     'rEVERB The default value of 40 you are referring is actually 0x40 (decimal 64)
     'and can be considered 50% as the range is 00..0x7F (decimal 00..127).
     'But this value is NOT the same as the reverb controller value (MIDI controller 91).
     '-------------
     'Regarding BASSMIDI reverb and chorus defaults the situation is more complicated.
     'But from a programming point of view your situation is simpler.
     'The default value of 40 you are referring is actually 0x40 (decimal 64) and can be considered
     ' 50% as the range is 00..0x7F (decimal 00..127). But this value is NOT the same as the
     ' reverb controller value (MIDI controller 91).
     
     'These 2 values are independent from each other. The default value 0x40 can be changed
     ' or set only with SysEx: F0 43 10 4C 02 01 0C 40 F7.
     ' F0 43 10 4C 02 01 0C [40] F7.
     'And the midi controller message 91 is interpreted as a value WITHIN this range.
     'So if you send a midi controller message 91 with value 127, that is interpreted as a reverb of 0x40.
     ' But if you change the reverb level to eg. 1 with SysEx: F0 43 10 4C 02 01 0C 01 F7
     'F0 43 10 4C 02 01 0C [01] F7
     'then midi controller message 91 with value 127 will be equal to Reverb level 1.
     ' ENTONCES LA CICFRA 8 01 0 40 ME DA LA REVERB!!!??
     'So you should not worry about user feedback since you change only the SysEx param within your program and that cannot be changed with midi controller messages.
     ' 0xf0 SYSEX 240
     ' para SYS EX OTRA RUTINA
     '' {240,127,127,4,1,127,127,127}
     ''{0xF0, 0x7F, 0x7F, 0x04, 0x01, 0x7F, 0x7F, 0xF7};
     '' SysEx: F0 43 10 4C 02 01 0C 40 F7. para reverv
     '' cuando se escribe a un archivo despues de F0 se pone un numero que dice
     '' cuantos bytes son el mensaje
     'message(1) = 240  'sysex
     'message(2) = 67
     'message(3) = 16
     'message(4) = 76
     'message(5) = 2
     'message(6) = 12
     'message(7) = 127 ''maximo valor  de reverv , medio es 64
     'message(8) = 247
     
     ' Print #1,"CAMBIANDO PANEO PAN, CANAL, PORTSAL ", PAN, canal, portsal
     'message(3) = PAN  ' EL PAN ENVIADO COMO VALUE O DATA BYTE
     ' EL MESSAGE 3 NO SE USA EL PORTOUT NO DEPENDE DE ELLO
     ' leng=8
     'Print #1,"send_message midiout(portsal) , p, leng ",midiout(portsal) , p, leng
     'On Local Error GoTo  errorcp
     '  result = send_message (midiout(portsal) , p, leng)
     
     message(1) = modo  'SEGUN EL CANAL EL MODO INDICA CHANGUE PAN B0 176
     message(2) = 10  ' 10 es el paneo
     message(3) = PAN ' cantidad de paneo
     
     ''Print #1,"CAMBIANDO PANEO PAN, CANAL, PORTSAL ", PAN, canal, portsal
     'message(3) = PAN  ' EL PAN ENVIADO COMO VALUE O DATA BYTE
     ' EL MESSAGE 3 NO SE USA EL PORTOUT NO DEPENDE DE ELLO
     leng=3
     'Print #1,"send_message midiout(portsal) , p, leng ",midiout(portsal) , p, leng
     'On Local Error GoTo  errorcp
     result = send_message (midiout(portsal) , pmsg, leng)
     'errorcp:
     'Dim n As Integer = Err
     '  Print #1,"error send_message change program",n
     
     'Print #1,"resultado de cambiar elpatch result patch", result, instru
     
     '// "Active stereo", Jimi-Hendrix-style
     '// sweep from almost-full left to almost-full right:
     'for (int position = 8; position < 127; position += 8) {
     '    channel.controlChange(PAN_CONTROLLER, position);
     '    try {
     '        Thread.sleep(500);
     '    } catch (InterruptedException e) {
     '    }
     '}
     
End Sub

Sub Eco (rever As UByte,  canal As UByte,portsal As UByte)
     'CAMBIO PANEO
     ''Controller parameter:   Par <ch> <con> <val>
     '' ej     0 Par ch=3 c=10 v=127  <--- al princpio
     ''    12010 Par ch=3 c=10 v=1  <--- en el medio
     ''    32010 Par ch=3 c=10 v=127
     ''PAN_CONTROLLER=10 podriamoas usar esta constante 91 hexadecimal= 144 + 16=160
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer ' canal 0 to 15 canal 0 es el 1
     If canal = 0 Then  '
          modo = 176   ' B0
     Else
          modo = 176 + canal
     End If
     
     message(1) = modo  'SEGUN EL CANAL EL MODO INDICA CONTROL CHANGUE  176 siempre para control changue
     message(2) = 91   'indica CONTROL DE reververacion O ECO ALGUNOS DICEN
     message(3) = rever  ' cantidad de reververacion
     leng=3
     result = send_message (midiout(portsal) , pmsg, leng)
     
End Sub
Sub Chorus (Coro As UByte,  canal As UByte,portsal As UByte)
     'CAMBIO chorus
     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer ' canal 0 to 15 canal 0 es el 1
     If canal = 0 Then  '
          modo = 176   ' B0 -> para todos los efectos
     Else
          modo = 176 + canal
     End If
     
     message(1) = modo  'SEGUN EL CANAL EL MODO INDICA CONTROL CHANGUE
     message(2) = 93  'indica CONTROL DE chorus
     message(3) = coro  ' cantidad de CHORUS
     leng=3
     result = send_message (midiout(portsal) , pmsg, leng)
     
End Sub

Sub pitchbend (bend As UShort, canal As UByte,portsal As UByte)
    Dim lsb As UByte = bend Mod 128
    Dim msb As UByte = bend \ 128 ' División entera

     Dim modo As UByte
     Dim leng As UInteger <8>
     Dim result As Integer ' canal 0 to 15 canal 0 es el 1
     If canal = 0 Then  '
          modo = 224   ' E0 ,,,14 
     Else
          modo = 224 + canal
     End If
     
     message(1) = modo  
     message(2) = lsb  
     message(3) = msb  
     leng=3
     result = send_message (midiout(portsal) , pmsg, leng)
     
End Sub

'-------------------------------------------
Sub limpiarLigaduras(cnt As UByte,pasoCol() As vec)
     Dim i1 As UByte
     Dim noHay As Integer=0
     
     For i1 =1 To cnt
          If pasoCol(i1).DUR >=1 And pasoCol(i1).DUR <=90 Then ' ya no hay ligaduras
               nohay=nohay+1
          End If
          
     Next i1
     Print #1,"LimpiarLigaduras nohay=",nohay,"cnt=";cnt
     Print #1,"LimpiarLigaduras 1 cnt =",1 ,cnt
     If nohay = cnt Then
          For i1=1 To cnt
               pasoCol(i1).liga=0
               pasoCol(i1).tiempoFigura=0
               pasoCol(i1).tiempoFiguraOld=0
          Next i1
          ligaglobal=0
     Else
          ligaglobal=1
     End If
     ' end  jmg 09-06-2021
     
End Sub

' ----------------------------------

Function vol (dura As UByte,  vel As UByte) As UByte
     If (dura >=46 And dura <= 90 ) Or (dura >=136 And dura <= 180 ) Then
          vol =0
     Else
          vol= vel
     End If
     
End Function

' SACAR EL CANAL DE LOS PARAMETROS NO SE USA


Sub GrabaMidiPlano() ' graba eventos midi a txt
     Print #1, "entra a GrabamidiPlano indicenotas ",indicenotas
     
     
     'gp = FreeFile
     gp=16
     Dim j1 As Integer
     Dim As String cadena
     Dim  As Integer punto= InStr(Nombre,".")
     
     cadena=Mid(Nombre,1,punto )+"txt"
     punto=InStrRev (cadena,"\")
     cadena=Mid(cadena,punto+1)
     
     'If Open (cadena For append As #gp ) > 0 Then
     '   Print #1, "error no abre el archivo  ", cadena
     '   Print #1, "Nombre  "; cadena
     '   Print #1, "error  "; Err'
     
     'Else
     '   Sleep 100
     '   Print #1, "abrio archivo  gp "; cadena, gp
     '  If FileExists( cadena  ) Then
     '    Print #1, "File found: " & cadena
     '  Else
     '    Print #1, "1 File not found: " & cadena
     '  End If
     
     
     
     For j1=1 To indicenotas
          Print #5, miditxt(j1).sumatiempo ;" ";
          
          If miditxt(j1).estado =1 Then
               Print #5, " on ";
          End If
          If miditxt(j1).estado =0 Then
               Print #5, " off";
          End If
          Print #5, "ch="; miditxt(j1).canal     ;" ";
          
          Print #5, "n=";miditxt(j1).nota      ;" ";
          Print #5, "v=";miditxt(j1).vel
          
          Print #1, miditxt(j1).sumatiempo ;" ";
          Print #1, miditxt(j1).canal     ;" ";
          Print #1, miditxt(j1).estado    ;" ";
          Print #1, miditxt(j1).nota      ;" ";
          Print #1, miditxt(j1).vel
          
          
          
          
     Next j1
     
     ''End If
     
     FileFlush(5)
     
     
     Close #5
     Print #1,"cerro gp?? donde mierda lo crea "
     
     '  If FileExists( cadena  ) Then
     '    Print #1, "File found: " & cadena
     '  Else
     '    Print #1, "2 File not found: " & cadena
     '  End If
     
     
     Sleep 1000
     
End Sub

Function sacarpath (s As String) As String
     
     Dim n As Integer
     n= InStrRev (s,"\")
     
     
     
     sacarpath=Mid(s,n+1)
     
End Function

Function tempoString (t As UByte) As String  ' para imprimir en archivo midi txt
     ''queson el 2do y 3er string ??? reveeer 20-12-2025
     Select Case  t  '''' TipoCompas As UByte
     Case  Tcompas2_4
          tempoString = "2/4 24 8"
     Case  Tcompas3_4
          tempoString = "3/4 24 8"
     Case  Tcompas4_4
          tempoString = "4/4 24 8"
     Case Tcompas5_8
          tempoString = "5/8 36 8"
     Case Tcompas6_8
          tempoString = "6/8 36 8"
     Case Tcompas7_8
          tempoString = "7/8 36 8"
     Case Tcompas9_8
          tempoString = "9/8 36 8"
     Case  Tcompas12_8
          tempoString = "12/8 36 8"
     Case Else
          tempoString = "4/4 24 8"
     End Select
     
End Function
Sub AbrirPort()
     Print #1,"abriendo port midi de salida por omision o default
     
     Dim As UByte k1
     Dim As Integer porterror
     k1=pmTk(0).portout
     portout=CInt(k1)
     
     '   Print #1,"midiout ",k1, *nombreOut(k1)
     If InStr(*nombreOut(k1),"Microsoft")>0 And  PORT_MICROSOFT=0 Then
          Print #1,"No se usa Microsoft"
     Else
          If listoutAbierto( k1) = 0 Then
               If listoutCreado( k1)=0 Then
                    midiout(k1) = rtmidi_out_create_default ( )
                    listoutCreado( k1)=1
               End If
               open_port midiout(k1),k1, nombreOut(k1)
               porterror=Err
               listoutAbierto( k1) = 1
               '       Print #1,"abro ",*nombreOut(k1)
               porterrorsub(porterror)
          Else
               Print #1,"PORT SALIDA POR DEFECTO YA ABIERTO "
          End If
     End If
     
     'Print #1,"-------------------------------------"
     '''''''midisal=midiout(0) ' el z
     
End Sub
'-------------playAll-----08-02-2025-------
Sub playAll(Roll As inst) ' play version 3 CON TICKS
     '<<< 30-03-2025 anda ok para roll desde ejec o Roll desde entrada manual >>>>
     ' en manual las velocidades son una sola semi fuerte, hasta que compas pueda
valorpan=64
For ntk=0 To 32
      pmTk(ntk).pan=CUByte(valorpan)
Next ntk
      pmTk(0).pan=CUByte(valorpan)
For ntkp=1 To 32
      pmEj(ntkp).pan=CUByte(valorpan) 
      tocaparam2(ntkp).pan=CUByte(valorpan)
Next ntkp
ntk=0
ntkp=1

     Print #1,"' ----------------------------------------"
     Print #1,"'               P L A Y  A L L"
     Print #1,"'------------------------------------------"
     
     ntk=0
     On Local Error GoTo fail 
     '''VerMenu=0
     '''  Print #midiplano, "0 Meta TrkName "; Chr(34); "Piano";Chr(34)
     '''en una camcion debere poner el nombre del track y no el default piano
     '' en el formato 1 los parametro de  tiempo van solo en el 1er track sin notas
     ReDim  MidiDatos (1 To 1) As miditxtsalida
     ReDim  NroEventoPista(1 )
     NroEventoPista(1)=3 'play cancion empieza en 4
     Dim NroEvento As integer
     If MIDIFILEONOFF = HABILITAR  Then
          '60 mill/60 = 1 millon us = 1 seg
          MICROSEGUNDOS_POR_NEGRA = 60000000/tiempoPatron ' 60 MILL /BPM
          '' SE AJUSTO A 2000 PARA ESCUCHAR LO MISMO A 60 DSRG POR NEGRA... 500
          '' NO ESTA CLARO EL  TEMPO EN BPM SON 60 EN TIEMPO 1000000 ,NI 500 NI 1000 NI 2000
          '' FALTRA ENTENDER MAS
          indicenotas=0
          Dim As String NombreTrack, tiempo
          
          If TipoCompas <> pmTk(0).tipocompas And TipoCompas > 0 Then
               tiempo = tempoString(TipoCompas)
               pmTk(0).tipocompas=TipoCompas
          ElseIf TipoCompas=0 Then
               tiempo = tempoString (pmTk(0).tipocompas)
               TipoCompas=pmTk(0).tipocompas
          End If
          midiplano=20
          Dim numc As Integer = CInt(pmTk(0).canalsalida) + 1
          NombreTrack= sacarpath(titulosTk(ntk))
          ''' SeqName es 0x03 en otras bibliografias viejas supongo
          Print #midiplano, "MFile 1 2 " + Str (1000)
          Print #midiplano, "MTrk"
          Print #midiplano, "0 Meta SeqName "; Chr(34);NombreTrack;Chr(34)
          Print #midiplano, "0 Meta Text "; Chr(34);"Creado por RollMusic"; Chr(34)
          Print #midiplano, "0 Tempo " + Str (MICROSEGUNDOS_POR_NEGRA)
          Print #midiplano, "0 TimeSig " + tiempo
          Print #midiplano, "0 KeySig 0 Major"
          Print #midiplano, "0 Meta TrkEnd"
          Print #midiplano, "TrkEnd"
          Print #midiplano, "MTrk"
          Print #midiplano, "0 Meta 0x09 "; Chr(34); *nombreOut(0) ;Chr(34)
          Print #midiplano, "0 Meta TrkName "; Chr(34); "Piano";Chr(34)
          Print #midiplano, "0 PrCh  ch="+ Trim(Str(numc))+ " "; "p=";pmTk(0).patch
          
     End If
     '''''View Print 1 To 4
     
     ' tiempo es cuantas negras en un minuto tiempoPAtron
     ' PLAY mas avanzado en un mismo acorde si son de distinta duracion
     ' sus notas se toca cada una con su propia duracion,el corde no termina
     ' hasta que termine de tocar la nota mas larga.
     ' abrir hasta 32 dispositivos
     'Dim Shared midiin As RtMidiInPtr
     Dim As Integer porterror,nousar
     porterror=Err
     PARAR_PLAY_MANUAL=NO
     PARAR_PLAY_EJEC=NO
     '''playloop=NO: PARALOOP INFINITO VIENE DE ALT + L
     playloop2=NO
     
     Dim As Integer i1
     Dim As UByte k1
     ' creoa todos los defaults siempre
     
     
     ' los nombres ya fueron cargados al inicio
     If  GrabarPenta=0  Then ' con 1 ya esta abierto
          Print #1,"abriendo port....play All"
          
          
          k1=pmTk(0).portout
          portout=CInt(k1)
          
          '   Print #1,"midiout ",k1, *nombreOut(k1)
          If InStr(*nombreOut(k1),"Microsoft")>0 And  PORT_MICROSOFT=0 Then
                    Print #1,"No se usa Microsoft"
          Else
               If listoutAbierto( k1) = 0 Then
                    If listoutCreado( k1)=0 Then
                         midiout(k1) = rtmidi_out_create_default ( )
                         listoutCreado( k1)=1
                    End If
                    open_port midiout(k1),k1, nombreOut(k1)
                    porterror=Err
                    listoutAbierto( k1) = 1
                           Print #1,"abro ",*nombreOut(k1)
                    porterrorsub(porterror)
               Else
                    Print #1,"pORT SALIDA YA ABIERTO EN PLAYALL"
               End If
          End If
          
          ''' isportopen(k1)
          Print #1,"-------------------------------------"
          '''''''midisal=midiout(0) ' el z
     End If
     
     
     '--------------------------------------------
     
     ''''''''midisal=midiout(pmTk(ntk).portout -1)
     
     '  Print #1,"Port usando en Play All ",portout
     
     indEscala=1 ' inicializamos la guiade escalas a la 1era
     
     Dim As Double tiempoDUR, tiempoFigura=0,tiempoFiguraOld=0,old_time_old=0
     tiempoDUR=(60/tiempoPatron) / FactortiempoPatron '60 seg/ cuantas negras enun minuto
     'Dim As Integer i1
     Dim As Integer i2,i3,i4,i5,j ,RepeIni,RepeFin,finalloop=0,comienzoloop=0
     Dim As Integer comienzo=1, final=pmTk(0).MaxPos,velpos =0,cntrepe,final2=0,comienzo2=0
     Dim As UByte canal=0,vel=90
     ' canal 0 es el 1 van d0 a 15
     
     Dim As Double start
     Dim As Integer cpar=0,nj, durj,tiempoFiguraSig
     Dim As UByte dura=0,duraold=0
     Dim As Integer liga=0,notapiano=0,old_notapiano=0, iguales=0, distintos=0
     Dim leng As UInteger <8>
     Dim result As Integer
     playloop2=NO
     ''27-04-2026 trampa para detener el barrido y el play a la vez pero no borrar la pantall
     '' y se quede esperando te cague...jaja
     If metronomoPistas_si=3   Then '27-04-2026
          ''terminar=NO_TERMINAR_CON_DATOS_CARGADOS : Parar_De_Dibujar=SI
          detenerpantalla()
          For x3 As Integer=1 To ritmo
               '' note , vel , canal , portsal ,i1, NroEvento
               '' el canal al pasar por el codigo es (canal -1) , el 10 es el 9
               noteon(77,120,9,0,1,1) '' NOTA VEL ,CANAL, PORTSAL
               If x3=1 then
                  ''terminar=NO_TERMINAR_BARRE_PANTALLA : Parar_De_Dibujar=NO
                  arrancarpantalla() 
               End If
               
               duracion(Timer, (60/(tiempoPatron)) / FactortiempoPatron)
               noteoff(77,25, 9,0,1,1) 'si no le doy volumen al off no se escucha una mierda
               ' ( note, vel,canal,portsal,i1,NroEvento )
          Next x3
     End If
     
     Paneo (pmTk(0).pan, pmTk(0).canalsalida,pmTk(0).portout)
     Eco   (pmTk(0).eco,  pmTk(0).canalsalida,pmTk(0).portout)
     Chorus(pmTk(0).coro,  pmTk(0).canalsalida,pmTk(0).portout)
     ChangeProgram ( pmTk(0).patch, pmTk(0).canalsalida, pmTk(0).portout)
     patchsal =pmTk(0).patch
     
     '' pero lo puse ahora despues para procesar efectos antes de empezar,,,,
     Print #1,"comienzo playaLL ==========> tiempoPatron =",tiempoPatron," FactortiempoPatron",FactortiempoPatron
     Print #1,"playAll         ==========> tiempoDur= 60/tiempoPatron*FactortiempoPatron =", tiempoDur
     jply=0:curpos=0
     
     comienzo=posicion
     
     
     If pasoZona1 > 0 Then
          comienzo=pasoZona1
          comienzoloop=comienzo
     End If
     
     If pasoZona2 > 0 Then
          final=pasoZona2
          finalloop=final
     End If
     
     STARTMIDI=Timer
     old_time_on=STARTMIDI
     ''Print #1,"old_time_on "; old_time_on

     tickUsuario=60/(tiempoPatron*PPQN*FactortiempoPatron) 
  '''tickUsuario=0.01041666 * 240/tiempoPatron *2
''*2 para usar hasta el tresillo de fusa
     ' SI TEMPOPATRON O VELOCIDAD ES 240 LA SEMIFUSA VALE ESO 0.01041666
     ' SI TIEMPOPATRON VALE 60 LA SEMIFUSA VALE X 4= 0,0416666
     Print #1,"TickUsuario "; tickUsuario
     
     ''Print #1,"VEO marca ejec enb onoff Roll.trk(1,NA).onoff   "; Roll.trk(1,NA).onoff
     'Print #1,"VEO Track(0).trk(1,1).ejec "; Track(0).trk(1,1).ejec
     ' ======================= FOR JPLY PLAYALL =======================
     ''Print #1,"cominzo final PARAR_PLAY_MANUAL "; comienzo , final, PARAR_PLAY_MANUAL
     Dim As Single ajuste=1.0
     portsal=pmTk(0).portout  '''no vamos a cambiar en la secuencia el midiout ni canal o si??
     canal=pmTk(0).canalsalida
     disparo=0
     
     '******************************************************************************
     ''//////////// E M P I E Z A EL LOOP DE PLAYALL UNA SOLA PISTA DE ROLL //////////
     '*************************************************************************************
     
     
     For jply=comienzo To final
          ''Print "*******************************************************************"
          ''Print "AL TERMINAR EL PLAY APARECE EL MENU. CON SHIFT-M APARECERA DE NUEVO"
          ''Print "******************************************************************"
          
          kNroCol= Int(jply/NroCol)
          If (kNroCol > 0) And (jply = NroCol * kNroCol) And (jply < MaxPos)Then
               posicion=jply
               curpos=0
               
          End If
          
          
          
          If PARAR_PLAY_MANUAL = SI Then
               If InStr(*nombreOut(portout),"Microsoft") > 0 And  PORT_MICROSOFT=0 Then
               Else
                    alloff( canal,portsal )
                    allSoundoff(canal,portsal )
               End If
               PARAR_PLAY_MANUAL=NO
               Print #1,"mefui de playall"
               Exit For
          End If
          ' puede pasar que el maxpos sea menro al final de la secuencia porque se agrego espacio
          If jply=MaxPos Then
               If InStr(*nombreOut(portout),"Microsoft") > 0 And  PORT_MICROSOFT=0 Then
               Else
                    alloff( canal,portsal)
                    allSoundoff(canal,portsal )
               End If
               Exit For
          End If
          ' no se si eliminarlo esto Compas no se si almacena los -1 -2 etc
          ''Print #1,"Roll.trk(1,NA).onoff si es uno sin sonido!! ",Roll.trk(1,NA).onoff
          ''Print #1,"pmTk(ntk).ejec  sonido!! ",pmTk(ntk).ejec
          If pmTk(0).vol > 13 Then ' 10%
               ajuste = pmTk(0).vol/127
               '''Print #1,"veo ajuste,pmTk(0).vol  "; ajuste, pmTk(0).vol
          Else
               ajuste=1
          End If

          ' o sea pmTk(0).vol es el ajuste se lo pasa como una fraccion del maximo rango 127
          If pmTk(0).ejec =1 Or Roll.trk(1,NA).onoff = 1 Then
               ' Print #1,"   UN ARCHIVO CON DATOS DE EJECUCION POR TECLADO CONVERTIDOS A ROLL"
          Else
               ''Print #1,"ARCHIVO DATOS EDICION MANUAL "
              
               If Compas(jply).vel = -1 Then
                    velpos=Vfuerte * ajuste  '120
               End If
               If Compas(jply).vel = -2 Then
                    velpos=Vdebil  * ajuste   '60
               End If
               If Compas(jply).vel = -3 Then
                    velpos=Vsemifuerte * ajuste ' 96
               End If
               If Compas(jply).vel = -4 Then
                    velpos=vdebil * ajuste
               End If
              '' Print #1,"velpos ";velpos
              ' If Compas(jply).nro > 0 Then ' marca del numero de compas 1 2 3 4 es el ultimo tiempo del compas
                '''    velpos=vdebil * ajuste
              ' End If
               
               'If Compas(jply).nro = 0 Then
               '    'vsemifuerte  ' para midipolano dividiones por partes veremso si se soluciona el sonido
               '     ' en la rutina vol , depende de la dur ajusta vol=0 o vol = velpos... no hay problema con los silencios
               'End If
         
          End If
          '  print #1," ---------------000000000000000000000-----------------"
          '  print #1," (((PALL 0:)))---TICK NRO:[";jply;"] ----------------"
          '  print #1," ---------------000000000000000000000-----------------"
          
          'Si el usuario ajusta el volumen del parametro de la pista
          'se calcula un factor de ajuste, debo guardas el ajuste en pmtk y en el archivo
          ' luego levantarlo pasarlo a pmtk
          '
          ''''''''INICIO DE METRONOMO AL COMIENZO DE LA SECUENCIA HAYA O NO NOTAS
          If metronomoPistas_si=3 And disparo=0 Then
               'Print #1,"LLAMA A METRONOMO EN PLAYALL!!! "
               terminar_metronomo=0
               retrasoMetronomo=retrasoMetronomoRoll
               disparo=1
               threadmetronomo = ThreadCall metronomo()
         SetThreadPriority(threadmetronomo , -1 ) 'VV
		End If
		
		''''''''
		
		' ============= For NB To NA ===============
		For i1=NB To NA
			' poner la velocidad original  del ejec si viene de una ejec
			' si es manual la velocidad se calcula como esta aca resta ver como identificar que
			' viene deuna ejec debo poner una marca
			If i1<= NA-13 Then
				' el off ya anda 01-03-2025!!! agregamos al final del if el 183 para que pase
				
				If (Roll.trk(jply, i1).nota >= 1) And Roll.trk(jply, i1).nota <= 12  And Roll.trk(jply, i1).dur >=1 And Roll.trk(jply, i1).dur <= 180 Or Roll.trk(jply, i1).dur <= 183 Or Roll.trk(jply, i1).dur <= 185 Then
					' por mas que achique en octavas, Notapiano se calcula respecto del nro
					' completo de octavas del piano ergo 115 es fijo siempre mientras
					
					Notapiano= i1
					'**** Notapiano= 115 - i1 <<<<< con este calculo de notapiano no hace falta grabar nota en el OFF
					'**** tampoco haria falta en el on pero  si es necesario para la visualizacion >>>>>
					' en menu podemos hacer lo mismo RollNota con off podemos sacar la nota de Notapiano
					Notapiano= Notapiano - restar (Notapiano)
''lo que hago es NotaPiano=nR - restar(nR) es la PianoNota
'' ej si nR del vector es 65 la PianoNota para tocar es 60
					''Print #1,"PALL 0:VEO LO CORRECTO DE NOTAPIANO "; Notapiano
					dura=Roll.trk(jply, i1).dur ' es una N 185 la duracion son lso ticks hasael off 1
					' llegamos al final de la Columna
					'      portsal=pmTk(0).portout  no vamos a cambiar en la secuencia el midiout ni canal o si??
					'      canal=pmTk(0).canalsalida
					
					If Roll.trk(jply, i1).dur =185  Then  ''' tiene N como nota es teclado vivo
						' Print #1,"playAll Roll.trk(jply, i1).onoff ,vol ";Roll.trk(jply, i1).onoff, Roll.trk(jply, i1).vol
                            vel=Roll.trk(jply, i1).vol  * ajuste
                         '      Print #1," LO TOMA COMO EJECUCION "
					End If
					' la duracion me da si suena o no
					Select CASE Roll.trk(jply, i1).dur
					Case 46 To  90  'silencios
						vel=0
					Case 138 To 180  'silencios
						vel=0
					Case Else
                            If Roll.trk(jply, i1).dur <> 185   Then 
                              If Roll.trk(jply, i1).onoff =2  Or Roll.trk(jply, i1).onoff =1 Then 
	                             vel=Roll.trk(jply, i1).vol
                                   If vel=0 Or vel=80 And velpos > 0 Then 'fix reposicion 12-09-2026
							                 vel=velpos
                                     ''Print #1,"VELOCIDAD POR LOGICA ";VEL
                                   ''Else                                 
                                    '' Print #1,"VELOCIDAD ROLL ";VEL
                                   End If
                              EndIf
                           EndIf
					End select
					
					If Roll.trk(jply, i1).onoff =2 Then ''VER  KOKITO SILENCIOS!!!
						NroEventoPista(1)= NroEventoPista(1) +1
						NroEvento=NroEventoPista(1)
						''Print #1,"noteon CUByte(Notapiano),vel,canal,portsal  ";CUByte(Notapiano),vel,canal,portsal
				Var JJJ=		ThreadCall noteon (CUByte(Notapiano),vel,canal,portsal,1,NroEvento)
                  ''    Print #1, " ON posicion ";jply;"  vel  ";vel; " dur "; Roll.trk(jply, i1).dur; "comp.nro ";compas(jply).nro
						'''''''''CONTROL METRONOMO SOLO debe DISPARAR UNA VEZ si ya disparo antes por otra osa no lo hara
						'    If metronomoPistas_si=3 And disparo=0 Then
						'        Print #1,"LLAMA A METRONOMO EN PLAYALL!!! "
						'        terminar_metronomo=0
						'        retrasoMetronomo=retrasoMetronomoRoll
						'        disparo=1
						'        threadmetronomo = ThreadCall metronomo()
						'    EndIf
						'
						''''''''
						
					End If
					If Roll.trk(jply, i1).onoff= 1 Then

						NroEventoPista(1)= NroEventoPista(1) +1
						NroEvento=NroEventoPista(1)
						'''Print #1,"noteoff CUByte(Notapiano),canal,portsal,1 "; CUByte(Notapiano),canal,portsal
				Var KKK=	THREADCALL noteoff (CUByte(Notapiano),vel/2,canal,portsal,1,NroEvento)
                      '''Print #1, " Off posicion ";jply;"  vel  ";vel/2
					End If
					
					
					'  Print #1, "PLAYALL AcordeOnIguales velpos ", velpos
				End If
				' YA BARRIO TODA LA COLUMNA AHORA ENVIA LOS NOTEON Y NOTEOFF
				' PERO LOS PODRIA HABER ENVIADO A MEDIDA QUE RECORRO NO NECESITO UN VECTOR DE
				' ACUMULAICON AHORA,,, creo!! habra necesidad de procesar algo antes de enviar
				' losnoteon y noteoff? talvez por ahora lo dejoa asi mas adelante veo de si
				' eliminar el control de simple y acorde....!!! 28-03-2025
				
			End If
			
			If i1 > NA-13 Then
				If Roll.trk(jply,i1).nota = 210 Then
					Print #1,"210 leido jply",jply
					playloop2=SI
					comienzo2=jply
				End If
				
				If Roll.trk(jply,i1).nota = 211 Then
					Print #1,"211 leido jply",jply
					final2=jply
					'---------- reset de las notas que no llegan a su off por un corte antes del off -- ok
					' deberia hacer el corte tambien si hay ejecuciones
					alloff(canal,portsal)
					allSoundoff(canal, portsal )
					'-------------------------------------------------
					
					If cntrepe > 0 Then
						cntrepe -= 1 
					Else
						cntrepe=Roll.trk(jply,i1).vol ' nro repeticiones en vertical +1
					End If
					If cntrepe =0 Then
						'comienzo=final+1
						final2=MaxPos
						If finalloop> 0 Then
							final2=finalloop
						End If
					End If
				End If
			End If
			
			
		Next i1
		'''  ya no hace falta mouse_event MOUSEEVENTF_MOVE, 1, 0, 0, 0
		' print #1,"---FIN -----paso:"; jply;" --------------------------------"
		threadduracion = ThreadCall duracion (old_time_on ,tickUsuario) ' si es cero no 1 no hay duracion es acorde
      ThreadWait(threadduracion)
 
		old_time_on=old_time_on + tickUsuario 'jmgtiempo
		
		
		If playloop=SI And jply= finalloop Then
			jply=comienzoloop -1
		End If
		If playloop2=SI And jply= final2 Then
			jply=comienzo2 -1
			If final2=finalloop Then
				If playloop=SI Then
					jply=comienzoloop -1
				Else
					final=MaxPos
					final2=Maxpos
					jply=final2
				End If
			End If
		End If
		
		
		tickUsuario=60/(tiempoPatron*PPQN*FactortiempoPatron)

	  Next jply
	''while (PeekMessage(NULL, hwnd, WM_MOUSEFIRST, WM_MOUSELAST, PM_REMOVE or PM_QS_INPUT))
	''Wend
	'-> LA ULTIMA NOTA SERA APAGADA CASI DE INMEDIATO POR EL alloff Y SOUNDOFF QUE SIGUEN
	' POR ESO DEJAMOS SONAR LA NOTA LA 2*DURACION QUE TIENE dura
	'' reldur(dura) 'la dduracion  a t=60 usamos eso a t=60
	duracion (Timer , 1 ) ''* relDur(dura))
	posicion=comienzo
	'======================
	' IF hay loop de repeticion se detecta en la posicion final Then
	' posicion = comienzorepe , con esto vuelvo a repetir un pedazo
	' o sea el final es el que me indica desde donde debo repetir solo ahce falta
	' insertar el final en Roll con 2 parametros dede donde repetir cuantas veces y este es el final
	' =========================l listo algoritmo mañana implemenamos
	'
	jply=0:curpos=0
	' 11-06-2021 se volvio a colocar 1 seg retardo para no escuchar un corte abrubto
	' al final, por ahroa no parpadea mas veremos....
	play=NO
	playb=NO
	disparo=0
	terminar_metronomo=1
	
	'''mouse_event MOUSEEVENTF_MIDDLEUP, 0, 0, 0, 0
	
	Dim As Integer checkejec
	For  iz As Short =1 To 32
		If CheckBox_GetCheck( cbxejec(iz))= 1  Or CheckBox_GetCheck( cbxgrab(iz))= 1 Then
			checkejec=1
		End If
		Exit For
	Next iz
	'If GrabarPenta=0 And GrabarEjec=HabilitaGrabar And Parar_De_Dibujar=NO And checkejec=0 Then
	'	' nada de off estamos en grabarpenta por teclado o Grabar o tocar ejecuciones
	'	'''????? YESTO PORQUE ?? 19-07-2026  
	'	k1=pmTk(0).portout
	'	Print #1,"midiout ",k1, *nombreOut(k1)
	'	alloff( canal,k1 )
	'	allSoundoff(canal,k1 )
	'	'out_free   midiout(k1)
	'	Print #1,"desmarco ",*nombreOut(k1)
	'	listoutAbierto(k1)=0
	'	close_port midiout(k1)
	'	''out_free   midiout(k1)
	'	
	'End If
	If MIDIFILEONOFF = HABILITAR Then
		Dim k1 As Integer
		For k1=4 To NroEventoPista(1)
			Print #midiplano,MidiDatos(1).datos(k1)
		Next k1
		Dim As Double TiempoAcumNew
		Dim As Integer T1
		
		TiempoAcumNew= Timer - STARTMIDI
		T1 =  TiempoAcumNew *  1000 * tiempoPatron/60
		''GrabaMidiPlano()
		Print #midiplano, T1 ;" Meta TrkEnd"
		Print #midiplano, "TrkEnd"
		MIDIFILEONOFF = DESHABILITAR
		Close 20
		
	End If
	VerMenu=1
	terminar_metronomo=1
	disparo=0
	

	
	trabaspace=0
	
	''ThreadDetach(thread2) ' 16-06-2022
	
	Exit Sub
	
	fail:
	Dim errmsg As String
	
	If  Err > 0 Then
		errmsg = "FAIL PlayAll Error " & Err & _
		" in function " & *Erfn & _
		" on line " & Erl & " " & ProgError(Err)
		Print #1, errmsg ,"jply ", jply, "i1 ";i1
	End If
	'FileFlush (-1)
	
	' ================================FIN PLAYALL <<=================
End Sub

' ---------------
'' Comparison function for qsort
Function QCompare Cdecl (ByVal e1 As Any Ptr, _
     ByVal e2 As Any Ptr) As Integer
     Dim As Integer el1, el2
     Static cnt As Integer
     
     'Get the call count and items passed
     cnt += 1
     'Get the values, must cast to integer ptr
     el1 = *(CPtr(Integer Ptr, e1))
     el2 = *(CPtr(Integer Ptr, e2))
     ' print #1,"Qsort called";cnt;" time(s) with";el1;" and";el2;"."
     'Compare the values
     If el1 < el2 Then
          Return( -1 )
     ElseIf el1 > el2 Then
          Return( 1 )
     Else
          Return( 0 )
     End If
End Function


' ----------------------

'http://www.music-software-development.com/music-sdk.html
'http://www.ccarh.org/courses/253/handout/midiprotocol/
' KARAOKEUSA WIN API https://www.freebasic.net/forum/viewtopic.php?t=25312
'For it to run equally on 32/64 bit's FBC, you'll probably have to:
'- replace all *Integer* with *Long* as a first step (fixed 32bit INT-Type) since,
'*Integer* on 64bit FBC, becomes a 64bit variable, which isn't wanted.
'------------------------
' LIBRARY MIDI DLL CARGA EJECUTA MIDI KARAOKE LICENCIA LPGL SE PUEDE USAR COMO LIB
'https://freebasic.net/forum/viewtopic.php?f=14&t=26725

Function restar (notaRoll As Integer) As Integer
     ' sale Notapiano dsde el nR indice vector,tambien sale la octava -> restar(i1) +1
     Select Case notaroll
     Case 0 To 11
          restar=0
     Case 13 To 24
          restar=1 '12 a 23
     Case 26 To 37
          restar= 2  '24 a 35
     Case 39 To 50
          restar= 3
     Case 52 To 63
          restar =4
     Case 65 To 76
          restar= 5
     Case 78 To 89
          restar=6
     Case 91 To 102
          restar= 7
     Case 104 To 115
          restar=8
     Case 117 To 128
          restar=9   '108 a 119
          
     End Select
     
End Function

Function SumarnR (notaPiano As Integer) As Integer
     ' dado la NotaPiano encuentro nR el indice del Vector Roll de visualizacion
     ' puedo devolver la octava tambien
     Select Case notaPiano
     Case 0 To 11
          SumarnR=0
     Case 12 To 23
          SumarnR=1
     Case 24 To 35
          SumarnR= 2
     Case 36 To 47
          SumarnR = 3
     Case 48 To 59
          SumarnR =4
     Case 60 To 71
          SumarnR= 5
     Case 72 To 83
          SumarnR=6
     Case 84 To 95
          SumarnR= 7
     Case 96 To 107
          SumarnR=8
     Case 108 To 119
          SumarnR=9
     Case 120 To 131
          SumarnR=10
          
     End Select
     
End Function

Function SumarnRk (notaPiano As UByte) As UByte
     ' dado la NotaPiano encuentro nR el indice del Vector Roll de visualizacion
     ' puedo devolver la octava tambien
     Select Case notaPiano
     Case 0 To 11
          SumarnRk=0
     Case 12 To 23
          SumarnRk=1
     Case 24 To 35
          SumarnRk= 2
     Case 36 To 47
          SumarnRk = 3
     Case 48 To 59
          SumarnRk =4
     Case 60 To 71
          SumarnRk= 5
     Case 72 To 83
          SumarnRk=6
     Case 84 To 95
          SumarnRk= 7
     Case 96 To 107
          SumarnRk=8
     Case 108 To 119
          SumarnRk=9
     Case 120 To 131
          SumarnRk=10
          
     End Select
     
End Function



Function sumar( ByVal ind As Integer) As Integer
     Dim res As Integer 'campiado segun nuevo algoritmo de octavas,,,
     ind=ind +1
     res= ind Mod 13
     If res = 0 Then
          sumar=1
     Else
          sumar=0
     End If
     
End Function


Sub duracion (old_time As Double, tiempoFigura As Double)
' retardo puro sin on ni off dejo de andar porque ???
'print #1,"En Duracion COMIENZA RETARDO En  time :"; old_time
'print #1, "tiempoFigura " , tiempoFigura ' o timestamp
'Static As Double start

If VERSION=10 Or VERSION=7  Then
Static As LARGE_INTEGER delay 
delay.QuadPart = -1 
  Do
    NtDelayExecution(FALSE,@delay)
  Loop Until Timer - old_time >= tiempoFigura
EndIf
If VERSION=11 Then
 Do
   t1=Timer
     Do ''retardo de 50 useg
    ASM PAUSE
   Loop While Timer-t1 < 0.000050 '50 us   
 Loop Until Timer - old_time >= tiempoFigura

EndIf

End Sub

Sub duraciontimer (old_time As Double, tiempoFigura As Double) '' ensegundos
     ' retardo puro sin on ni off dejo de andar porque ???
     'print #1,"En Duracion COMIENZA RETARDO En  time :"; old_time
     'print #1, "tiempoFigura " , tiempoFigura ' o timestamp
'''consume mucha cpu y el error de windows 11 era el sleep en playall
Do
   t1=Timer
     Do ''retardo de 50 useg
    ASM PAUSE
   Loop While Timer-t1 < 0.000050 '50 us   
Loop Until Timer - old_time >= tiempoFigura
     
End Sub
'print #1,"Fin duracion"


Sub listports( )
     
     
     Print #1,"LISTPORTS portsout, portsin", portsout, portsin
     If  portsin=0 Then
          portsin=2
     End If
     If  portsout=0 Then
          portsout=2
     End If
     
     ReDim listout(0 To portsout -1)
     ReDim listin (0 To portsin  -1)
     ' saco de la lista los ports ya abiertos
     Print #1,"LISTPORTS despuesde redim "
     
     Dim nombre As ZString Ptr
     Dim aviso As String = " Abierto"
     Dim temp As String=""
     Dim lg As Integer
     ' "Output port"
     
     Dim  As Integer i,j
     Print #1,"LISTPORTS p portsout "; portsout
     If  portsout= 0 Then
          Print #1,"LISTPORTS portsout 0 "
          Exit Sub
     End If
     For i = 0 To portsout -1
          If listoutAbierto (i) =0 Then
               nombre = nombreOut(i)
               If InStr(*nombre,"Microsoft") > 0 And  PORT_MICROSOFT=0 Then ' microsoft no funa bien
                    listout(i) = "Crash No usar Microsoft"
                    Print #1,"listout(i) ",listout(i)
                    
               Else
                    listout(i) = *nombre
                    Print #1,"listout(i) ",listout(i)
               End If
          End If
          If listoutAbierto (i) =1 Then
               '    lg=Len(*port_name(, i))
               nombre = nombreOut(i)
               If InStr(*nombre,"Microsoft") > 0 And  PORT_MICROSOFT=0 Then
                    listout(i) = "Crash No usar Microsoft"
                    Print #1,"listout(i) ",listout(i)
                    
               Else
                    listout(i)=*nombreOut(i) +aviso
               End If
               
          End If
          
     Next
     temp=""
     ' entradas copia
     If  UBound (nombreIn,1) > 0 Then
          For i = 0 To portsin -1
               If listInAbierto (i) =0 Then
                    nombre = nombreIn(i)
                    If InStr(*nombre,"Microsoft") > 0 And  PORT_MICROSOFT=0 Then ' microsoft no funa bien
                         listin(i) = "Crash No usar Microsoft"
                         Print #1,"listin(i) micro ",listin(i)
                         
                    Else
                         listin(i) = *nombre
                         Print #1,"listin(i)  2 ",listin(i)
                    End If
               End If
               If listInAbierto (i) =1 Then
                    nombre = nombreIn(i)
                    If InStr(*nombre,"Microsoft") > 0 And  PORT_MICROSOFT=0 Then
                         listin(i) = "Crash No usar Microsoft"
                         Print #1,"listin(i) micro  2",listin(i)
                    Else
                         
                         listin(i)=*nombreIn(i) +aviso
                         
                    End If
                    
               End If
               
          Next i
     Else
          listin(0)="No hay ports de entrada"
     End If
     temp=""
     
     
     
End Sub
' SUBRUTINAS PARA TRASPONER ADICIONALES PARA TICKS
'---PARA TRASPONER--VERTICALMENTE--------->
'' BuscoComienzoNota SOLO PARA TRASPONER SI LA CAMBIO PARA OTRA COSA SE JODE
Sub BuscoComienzoNota(Roll As inst, desdet As Integer, jpt As Integer, i1 As Integer, ByRef jpt2 As Integer, cant As Integer  )
     Print #1, "===>>  entro a BuscoComienzoNota "
     'buscamos onoff=2 , dada la posicion de un onoff=1 dentro del rango
     'jpt, i1  es la posicion de entrada del onoff=1 son fijas
     'jpt2 , i2 la salida si existe de onoff=2 ,si existe todo se traspone
     ' jpt es el eje x horizontal, i1 el vertical
     ' barremos el horizontal desde jpt hacia valores mas pequeños vamos a la izquierda
     ' O PODEMOS IR DESDE IZQUIERDA HASTA EL OFF 1 ES IGUAL
     '----- NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA
     ' NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA
     '  NO ANDA  NO DETECTA EL ONOFF=2!!!!! UNA MIERDA YA NO SE QUE PASA
     ' VERSION390 MIRAR ESTE CODIGO PARA CORREGIR P+    P+    I  >
     ' HACER UN ROLL CON ESTE CASO SOLAMENTE,,, 3-06-2026
     Print #1,"-------------------------------------------------------"
     Print #1, " ENTRA BUSCOCOMIENZONOTA CANT ";cant
     Dim As Integer kx, ky
     Print #1,"Entra Busco ON el off1 esta en jpt,  i1 ", jpt, i1
     Print #1,"ENTRO UN OFF1 ? EN IN1 ";Roll.trk (jpt,i1).onoff
     
     Dim ind As Integer
     jpt2=0
     If cant > 0 Then  ' UP  'este  cant no es el delta de zona es para trasponer flecha arriba abajo
          ind = i1 + cant
          ind = ind + sumar(ind)
     End If
     If cant < 0 Then  ' DOWN
          ind = i1 + cant
          ind = ind - sumar(ind)
     End If
     Dim As Integer NP
     NP=i1 - restar (i1)
     If cant=0 Then
          ind=i1
          ind = ind + sumar(ind)
     End If
     Print #1, "i1 ind NP ", i1, ind, NP
     Print #1,"desdet "; desdet ; " hasta jpt ";jpt
     For kx =jpt To desdet Step -1    ' desde el off1 hasta pasozona1 retrocedemos es lo mismo
          ''Print #1,"kx : ";kx;" onoff: "; Roll.trk (kx,ind).onoff; " ind: "; ind; " NP: ";NP
          If Roll.trk (kx,ind).onoff > 0  Then
               Print #1,"kx Roll.trk (kx,ind).onoff ";kx;" ";Roll.trk (kx,ind).onoff
               Print #1,"kx Roll.trk (kx,ind).dur   ";kx;" ";Roll.trk (kx,ind).dur
          End If
                     '                                            para notas ligadas la segunda no tiene onoff=2 o podria ponerle onoff 3  
          If  Roll.trk (kx,ind).onoff = 2 Or (Roll.trk (kx,ind).nota >=1 And  Roll.trk (kx,ind).nota <=12 )Then
               Print #1,"//encontro un ON// jpt2 ind  ";kx,ind
               jpt2=kx
               Print #1,"encontro on jpt2 ",jpt2
               Exit For
          End If
     Next kx
     
     Print #1,"sale BuscoComienzoNota Busco ON  jpt2 ind ",jpt2,ind
     If jpt2=0 Then
          Print #1,"No encuentra el onof 2 que esta adentro???? !!!!"
     Else
          Print #1,"//encontro un ON// jpt2 ind  ";kx,ind
     End If
End Sub

Sub BuscoComienzoNotaOLD(Roll As inst, desdet As Integer, jpt As Integer, i1 As Integer, ByRef jpt2 As Integer, cant As Integer  )
     'buscamos onoff=2 , dada la posicion de un onoff=1 dentro del rango
     'jpt, i1  es la posicion de entrada del onoff=1 son fijas
     'jpt2 , i2 la salida si existe de onoff=2 ,si existe todo se traspone
     ' jpt es el eje x horizontal, i1 el vertical
     ' barremos el horizontal desde jpt hacia valores mas pequeños vamos a la izquierda
     ' O PODEMOS IR DESDE IZQUIERDA HASTA EL OFF 1 ES IGUAL
     '----- NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA
     ' NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA
     '  NO ANDA  NO DETECTA EL ONOFF=2!!!!! UNA MIERDA YA NO SE QUE PASA
     Print #1,"-------------------------------------------------------"
     Print #1, " ENTRA BUSCOCOMIENZONOTA CANT ";cant
     Dim As Integer kx, ky
     Print #1,"Entra Busco ON el off1 esta en jpt,  i1 ", jpt, i1
     Print #1,"ENTRO UN OFF1 ? EN IN1 ";Roll.trk (jpt,i1).onoff
     
     Dim ind As Integer
     jpt2=0
     If cant > 0 Then  ' UP  'este  cant no es el delta de zona es para trasponer flecha arriba abajo
          ind = i1 + cant
          ind = ind + sumar(ind)
     End If
     If cant < 0 Then  ' DOWN
          ind = i1 + cant
          ind = ind - sumar(ind)
     End If
     Dim As Integer NP
     NP=i1 - restar (i1)
     If cant=0 Then
          ind=i1
          ind = ind + sumar(ind)
     End If
     Print #1, "i1 ind NP ", i1, ind, NP
     Print #1,"desdet "; desdet ; " hasta jpt ";jpt
     For kx =jpt To desdet Step -1    ' desde el off1 hasta pasozona1 retrocedemos es lo mismo
          ''Print #1,"kx : ";kx;" onoff: "; Roll.trk (kx,ind).onoff; " ind: "; ind; " NP: ";NP
          If Roll.trk (kx,ind).onoff > 0  Then
               Print #1,"kx Roll.trk (kx,ind).onoff ";kx;" ";Roll.trk (kx,ind).onoff
               Print #1,"kx Roll.trk (kx,ind).dur   ";kx;" ";Roll.trk (kx,ind).dur
          End If
          
          If  Roll.trk (kx,ind).onoff = 2 Then
               Print #1,"//encontro un ON// jpt2 ind  ";kx,ind
               jpt2=kx
               Print #1,"encontro on jpt2 ",jpt2
               Exit For
          End If
     Next kx
     
     Print #1,"sale BuscoComienzoNota Busco ON  jpt2 ind ",jpt2,ind
     If jpt2=0 Then
          Print #1,"No encuentra el onof 2 que esta adentro???? !!!!"
     Else
          Print #1,"//encontro un ON// jpt2 ind  ";kx,ind
     End If
End Sub

Sub BuscoFinalNota   (Roll As inst, hastat as Integer, jpt As Integer, i1 As Integer, ByRef jpt3 As Integer,  dura As Integer, funcion As string)
     
     Print #1, "===>>  entro a BuscoFinalNota CON intervalo "
     Print #1,"-------------------------------------------------------"
     
     Dim As Integer kx
     Print #1,"Entra Busco OFF del ON recibido,, hastat ,jpt,  i1 ",hastat, jpt, i1
     ' el on si esta en el intervalo se mueve si o si
     ' solo debo detectar 1ero que el off esta fuera del intervalo y 2do ir mas halla
     ' encontrar el off y trasponerlo junto al ON que se mueve si o si,
     
     If funcion="LIGADOS" Then
          Print #1, "funcion "; FUNCION; " desde ";jpt+1 ;"  hastat "; hastat
          For kx =jpt+1 To hastat '''
               
               If  Roll.trk (kx,i1).onoff = 1 Then '''And Roll.trk (kx,i1).dur > 0 Then
                    Print #1,"//encontro un OFF// jpt3 i1  ";kx,i1
                    jpt3=kx
                    Exit For    '23-12-2025
               End If
          Next kx
          
          Exit SUB
     End If
     
     
     
     Dim  As Integer durv, limite
     If dura > 0 Then
          durv=DurXTick(dura) ' FIX 0.337
          limite=jpt+ durv +1 ' FIX 0.337
     Else
        If pasoZona2=0 Then '' fix 0.412 24-08-2026 no debe pasar de la zona si hay zona jeje   
          limite=MaxPos ' FIX 0.4337
        Else
          limite=pasoZona2    
        EndIf   
     End If
     ' es ilogico con limite funciona quiere  decir que barre dos veces la misma nota ON
     ' no entiendo si barre hasta MaxPos mueve mas off1 por fuera de la zona y mucho mas halla!!!
     ' asi funciona no le busques la logica jajjaaja
     '------------------------
     
     
     
     '----------------
     For kx =jpt+1 To limite '''' Maxpos  '' + una redonda ?? 96*4
          
          If  Roll.trk (kx,i1).onoff = 1 Then '''And Roll.trk (kx,i1).dur > 0 Then
               '  Print #1,"//encontro un OFF// jpt3 i1  ";kx,i1
               jpt3=kx
               If jpt3 <= hastat And funcion <> "mover" Then
                    jpt3=1 'esta en el rango
               End If
               Exit For    '23-12-2025
          End If
     Next kx
     
     
End Sub
'----------**************--------PARA EJECS---SIN INTERVALOS BUSQUEDA PLANA
Sub BuscoFinalNotaEJECS   (Track() As sec, hastat as Integer, jon As Integer, i1 As Integer, ByRef joff As Integer)
     
     Print #1, "===>>  entro a BuscoFinalNota EJECS, lo mas sencillo busca en linea recta el primer off1"
     Print #1,"-------------------------------------------------------"
     
     Dim As Integer kx
     Print #1,"Entra Busco OFF del ON recibido,, hastat ,jpt,  i1 ",hastat, jon, i1
     ' el on esta en jpt es dato
     ' encontrar el off hacia derecha y nada mas
     ' i1 entrada de la posicion vertical eje y fija
          Print #1, "desde el on "; jon+1 ;"  hastat final maxpos "; hastat

          For kx =jon+1 To hastat 
            If Track(ntk).trk(kx,i1).onoff = 1 Then '''And Roll.trk (kx,i1).dur > 0 Then
               Print #1,"//encontro un OFF// joff i1  ";kx,i1
               joff=kx
               Exit For   
            End If
          Next kx
  
     
End Sub


'-------------*******************
Sub BuscoFinalNotaOLD   (Roll As inst, hastat As Integer, jpt As Integer, i1 As Integer, ByRef jpt3 As Integer,  dura As Integer) '', funcion As string)
     '' PUSE LAS CONDICIONES ANTERIORES Y NO SE CORRIGIO EL ALT-O TRASPONER
     ' LA VERSION 0.35101 ANDA BIEN LA TRASPOSICION CON ALT_O
     ' VER PORQUE ACA NO..!!
     Print #1,"-------------------------------------------------------"
     ''POR AHORA ES IGUAL A LA OTRA moverBuscoFinalnota habia una condicion
     '' diferente si no la encuentro en un tiempo las unificare de nuevo.,...
     ''' es ode funcion "mover" otro parametro ,,,,
     Dim As Integer kx
     'Print #1,"Entra Busco OFF del ON recibido,, hastat ,jpt,  i1 ",hastat, jpt, i1
     ' el on si esta en el intervalo se mueve si o si
     ' solo debo detectar 1ero que el off esta fuera del intervalo y 2do ir mas halla
     ' en contrar el off y trasponerlo junto al ON que se mueve si o si,
     
     Dim  As Integer durv, limite
     If dura > 0 Then
          durv=DurXTick(dura) ' FIX 0.337
          limite=jpt+ durv +1 ' FIX 0.337
     Else
          limite=MaxPos ' FIX 0.4337
     End If
     If dura=185 Then
          durv=768 'dos redondas trasponer anda mal
          limite=jpt+ durv  ' 20-01-2026  trasponer andaba  mal
          ' limite=MaxPos ''' ESTO ESTABA CUANDO FUNCIONABA ALT_O
     End If
     
     ' es ilogico con limite funciona quiere  decir que barre dos veces la misma nota ON
     ' no entiendo si barre hasta MaxPos mueve mas off1 por fuera de la zona y mucho mas halla!!!
     ' asi funciona no le busques la logica jajjaaja
     For kx = limite To jpt+1 Step -1 '''' Maxpos  '' + una redonda ?? 96*4
          
          If  Roll.trk (kx,i1).onoff = 1 Then '''And Roll.trk (kx,i1).dur > 0 Then
               '  Print #1,"//encontro un OFF// jpt3 i1  ";kx,i1
               jpt3=kx
               '' ESTO ESTABA CUANDO FUNCIONABA ALT_O
               'If jpt3 <= hastat And funcion <> "mover" Then
               '   jpt3=1 'esta en el rango
               'EndIf
               Exit For    '23-12-2025
          End If
     Next kx
     
     
     
End Sub


Sub moverDatosenY (Roll As inst, jpt As Integer, i1 As Integer,cant As Integer)
     Dim ind As Integer
     If cant > 0 Then  ' UP
          ind = i1 + cant
          ind = ind + sumar(ind)
     End If
     If cant < 0 Then  ' DOWN
          ind = i1 + cant
          ind = ind - sumar(ind)
     End If
     
     
     Roll.trk(jpt,ind).nota = Roll.trk(jpt,i1).nota
     Roll.trk(jpt,ind).dur  = Roll.trk(jpt,i1).dur
     Roll.trk(jpt,ind).vol  = Roll.trk(jpt,i1).vol
     Roll.trk(jpt,ind).pan  = Roll.trk(jpt,i1).pan
     Roll.trk(jpt,ind).pb   = Roll.trk(jpt,i1).pb
     Roll.trk(jpt,ind).inst = Roll.trk(jpt,i1).inst
     Roll.trk(jpt,ind).onoff = Roll.trk(jpt,i1).onoff
     
     Roll.trk(jpt,i1).nota = 181
     Roll.trk(jpt,i1).dur  = 0
     Roll.trk(jpt,i1).vol  = 0
     Roll.trk(jpt,i1).pan  = 0
     Roll.trk(jpt,i1).pb   = 0
     Roll.trk(jpt,i1).inst = 0
     Roll.trk(jpt,i1).onoff = 0
     
     
End Sub
'------------
'------------
Sub borrarZona(todo As String )
'' y track(0) 01-07-2026
     Dim As Integer jpt, i1
     ' falta no borrar los off1 que no tiene su on dentro de la zona y borar los off1 que esten fuer
     ' y  su on dentro
     'Print #1,"entro a borrazona"
     Dim As Integer jpt2,jpt3, dura
If todo<> "TODO" Then
     For jpt=pasozona2 To pasozona1 Step -1
          For i1=NB To NA
               'COPIADO DE trasponerRoll rutinas trasponer Busco.....
               '-------------
               If Roll.trk(jpt,i1).onoff = 1  Then
                    jpt2=1
                    BuscoComienzoNota    Roll, pasozona1, jpt , i1 ,  jpt2 , 0
                    If jpt2 = 0  Then ' no borra off1 cuyo on esta fuera de zona
                         Continue For
                    End If
               End If
               
               If Roll.trk(jpt,i1).onoff = 2 And jpt > pasozona1 And jpt < pasozona2  Then
                    'busco si su off1 esta en el rango si no lo esta lo muevo tambien
                    Print #1,"-------------------------------------------------------"
                    Print #1,"ENTRO A UN OFF2 ON BUSCO SU OFF1 FUERA DE ZONA A DERECHA"
                    jpt3=1
                    dura=Roll.trk(jpt,i1).dur
                    BuscoFinalNota    Roll, pasozona2, jpt , i1 ,  jpt3 ,dura,""
                    
                    If jpt3 > 1  Then
                         'borro el off1 fuera de la zona,, ACA USO PARA BORRAR DUR=0!!!
                         Roll.trk(jpt3,i1).nota = 181
                         Roll.trk(jpt3,i1).dur  = 0
                         Roll.trk(jpt3,i1).vol  = 0
                         Roll.trk(jpt3,i1).pan  = 0
                         Roll.trk(jpt3,i1).pb   = 0
                         Roll.trk(jpt3,i1).inst = 0
                         Roll.trk(jpt3,i1).onoff = 0
                    End If
               End If
               
               '-----------------------
               Roll.trk(jpt,i1).nota = 181
               Roll.trk(jpt,i1).dur  = 0
               Roll.trk(jpt,i1).vol  = 0
               Roll.trk(jpt,i1).pan  = 0
               Roll.trk(jpt,i1).pb   = 0
               Roll.trk(jpt,i1).inst = 0
               Roll.trk(jpt,i1).onoff = 0
          Next i1
     Next jpt
' todo elresto queda igual maxpos posn etc se hizo un agujero en la secuencia nada mas
EndIf
     '-------------achicar secuencia
  If todo="TODO" Then ' copiar toda la secuencia desde pazozona 2 y hasta el final en pasozona1 hasta el final
       jpt3=pasoZona1
   If pasozona2 < pmTk(ntk).MaxPos Then 
  ''contraemos la secuencia copiando lo q hay despues de pasozona2 hasta el final 
   ''y lo movemos a partir de pasozona1
           For jpt=pasozona2 To pmTk(ntk).MaxPos
               For i1=NB To NA
                    Roll.trk(jpt3,i1).nota = Roll.trk(jpt,i1).nota
                    Roll.trk(jpt3,i1).dur  = Roll.trk(jpt,i1).dur
                    Roll.trk(jpt3,i1).vol  = Roll.trk(jpt,i1).vol
                    Roll.trk(jpt3,i1).pan  = Roll.trk(jpt,i1).pan
                    Roll.trk(jpt3,i1).pb   = Roll.trk(jpt,i1).pb
                    Roll.trk(jpt3,i1).inst = Roll.trk(jpt,i1).inst
                    Roll.trk(jpt3,i1).onoff = Roll.trk(jpt,i1).onoff 
     
        Roll.trk(jpt,i1).nota=0 
        Roll.trk(jpt,i1).dur =0
        Roll.trk(jpt,i1).vol =0 
        Roll.trk(jpt,i1).pan =0 
        Roll.trk(jpt,i1).pb  =0 
        Roll.trk(jpt,i1).inst  =0
        Roll.trk(jpt,i1).onoff =0
               Next i1
               jpt3=jpt3+1
          Next jpt
   EndIf
   If pasozona2 = pmTk(ntk).MaxPos Then '' borramos sin mover nada
       For jpt=pasozona1 To pmTk(ntk).MaxPos
       For i1=NB To NA 
         Roll.trk(jpt,i1).nota=0
         If jpt=pasozona1 And i1=pasoZona1y  Then
            Roll.trk(jpt,i1).dur =182
         Else
            Roll.trk(jpt,i1).dur =0
         EndIf
         Roll.trk(jpt,i1).vol =0 
         Roll.trk(jpt,i1).pan =0 
         Roll.trk(jpt,i1).pb  =0 
         Roll.trk(jpt,i1).inst  =0
         Roll.trk(jpt,i1).onoff =0
       Next i1
     Next jpt
   EndIf 
   posn=pasozona1  '01-07-2026
   MaxPos=posn+6
   posicion=posn
   pmTk(ntk).MaxPos=MaxPos '01-07-2026
     pasozona1=0: pasozona2=0
     'Print #1,"CHAU llamo a borrazona"
   Print #1,"posn, posishow  de mierda al cortar secuencia ",posn, posishow 
   If posn > posishow Then 
      curpos=posn-posishow
   Else
      curpos=posishow
   EndIf
  EndIf
Print #1,"curpos ",curpos




End Sub

Sub borrarZonaOLD()
     Dim As Integer jpt, i1
     ' falta no borrar los off1 que no tiene su on dentro de la zona y borar los off1 que esten fuer
     ' y  su on dentro
     'Print #1,"entro a borrazona"
     Dim As Integer jpt2,jpt3, dura
     For jpt=pasozona2 To pasozona1 Step -1
          For i1=NB To NA
               'COPIADO DE trasponerRoll rutinas trasponer Busco.....
               '-------------
               If Roll.trk(jpt,i1).onoff = 1  Then
                    jpt2=1
                    BuscoComienzoNota    Roll, pasozona1, jpt , i1 ,  jpt2 , 0
                    If jpt2 = 0  Then ' no borra off1 cuyo on esta fuera de zona
                         Continue For
                    End If
               End If
               
               If Roll.trk(jpt,i1).onoff = 2 And jpt > pasozona1 And jpt < pasozona2  Then
                    'busco si su off1 esta en el rango si no lo esta lo muevo tambien
                    Print #1,"-------------------------------------------------------"
                    Print #1,"ENTRO A UN OFF2 ON BUSCO SU OFF1 FUERA DE ZONA A DERECHA"
                    jpt3=1
                    dura=Roll.trk(jpt,i1).dur
                    BuscoFinalNotaOLD    Roll, pasozona2, jpt , i1 ,  jpt3 ,dura
                    
                    If jpt3 > 1  Then
                         'borro el off1 fuera de la zona
                         Roll.trk(jpt3,i1).nota = 181
                         Roll.trk(jpt3,i1).dur  = 0
                         Roll.trk(jpt3,i1).vol  = 0
                         Roll.trk(jpt3,i1).pan  = 0
                         Roll.trk(jpt3,i1).pb   = 0
                         Roll.trk(jpt3,i1).inst = 0
                         Roll.trk(jpt3,i1).onoff = 0
                    End If
               End If
               
               '-----------------------
               Roll.trk(jpt,i1).nota = 181
               Roll.trk(jpt,i1).dur  = 0
               Roll.trk(jpt,i1).vol  = 0
               Roll.trk(jpt,i1).pan  = 0
               Roll.trk(jpt,i1).pb   = 0
               Roll.trk(jpt,i1).inst = 0
               Roll.trk(jpt,i1).onoff = 0
          Next i1
     Next jpt
     
     pasozona1=0: pasozona2=0
     'Print #1,"CHAU llama a borrazona"
End Sub
function esNotaLigada (dur1 As UByte) As boolean
     Print #1,"///ESNOTALIGADA ??????? ",dur1
     If dur1 >= 91 And dur1 <= 180 Then  '''es ligada +
          esNotaLigada=TRUE
          Print #1,"es nota ligada ",dur1
     Else
          esNotaLigada=FALSE
          Print #1,"NO ES nota ligada ",dur1
     End If
     
End Function
Sub BuscoOtrosOn(Roll As inst, jpt As Integer, ByRef jpt4on As integer, i1 As integer, jpt3off As integer) ' jpt3 es entrada, jpt4 salida
     ' encuentra los on siguientes hasta el off pero esos on no tienen onoff=2 porque no suenan
     ' asi lo  cree cuando son ligados
     jpt4on=0
     For i3 As Integer =jpt To jpt3off
          If Roll.trk(i3,i1).onoff = 0  And  (Roll.trk(i3,i1).nota >=1 And Roll.trk(i3,i1).nota >=12 ) Then '''' mas exavto nuevo 23-08 Roll.trk(i3,i1).dur > 0 And Roll.trk(i3,i1).dur <= 180 Then
               jpt4on=i3
               Exit Sub
          End If
     Next i3
     
End Sub
'---------
Sub trasponerRoll( cant As Integer, Roll As inst, encancion As Integer)
     On Local Error GoTo failtraspo
     ' ajustado para que mueva notas ligadas internas a una zona la 1era tendra su onoff=2 las otras solo
     ' el dur pero su onoff sera 0 no 2 ,  en zona se detecta on por eso fallaba..
     ' P+  I+   I  > .. solo P+ tiene onoff=2  y > onoff=1
     'AJUSTADO DE NUEVO 11-09-2021 CON EL NUEVO ALGORITMO DE OCTAVAS
     ' adaptado para ticks 06-03-2025
     '-----------------------------------------------
     ' PARA TICKS DEBO IDENTIFICAR ELONOFF=2 MOVERLO CON SU CORRESPONDIENTE ONOFF=1
     ' SI HAY UN ONOFF=1 O SEA FIN DE NOTA, Y NO ESTA EL COMIENZO DE LA NOTA DENTRO DEL
     ' GRUPO O ZONA, ESA NOTA NO SE MUEVE!!
     ' EL INTERVALO DE ZONA COMENZARA EN UNA POSICION O TICKS=X Y FINALIZARA EN OTRA TICKS=Y
     ' EL ALGORITMO SOLO NECESITA CORREGIR LOS FINALES DE NOTA,SERIA SI ENCUENTRO UN FINAL
     ' ONOFF=1 Y ME MUEVO HACIA ATRAS BUSCANDO HORIZONTALMENTE UN ONOFF=2 DE COMIEZNO DE ESA NOTA
     ' ENTONCES SE MUEVE EL FINAL.. SI NO LO ENCUENTRO ESE ONOFF=1 NO SE MUEVE,,
     ' AL REVES SI TENGO UN ONOFF=2 COMIENZO DENTRO DEL RANGO SE MUEVE AUNQUE SU ONOFF=1 O
     'FINAL ESTE FUERA DEL RANGO, PARA ESO DEBO BUSCAR EL ONOFF=1 DE ESA NOTA AUNQUE ESTE MAS
     ' HALLA DEL PASOZONA2 O FINAL DEL GRUPO Y MOVERLO,,,
     ' CONSTRUIR UNA RUTINA QUE BUSQUE COMIENZO DE NOTA SI LE LLEGA UN ONOFF1 Y SI LE LLEGA
     ' UN COMIENZO ONOFF2 QUE BUSQUE SU ONOFF1 Y VER SI ESTA DENTRO DEL GRUPO Y EN CASO QUE NO LO
     ' ESTE MOVERLO DE TODAS FORMAS AUNQUE ESTE MAS HALLA DEL RANGO.
     '------------------------------------------------
     ' 1) FUNCIONA BUSCAR EL ON A IZQUIERDA DADO UN OFF 1 O SEA OFF. <--- LISTO
     ' 2) AHORA FALTA BUSCAR UN OFF 1 A DERECHA DADO UN OFF 2 O SEA ON, EN ESTE  CASO SI LO ENCUENTRO
     '    QUE SE FUE DEL INTERVALO A LA DERECHA SOLO DEBO AGRANDAR EL INTERVALO A LA DERECHA HASTA
     '    ALCANZAR ESE OFF, PERO PODRIAN ENTRAR OTRAS NOTAS. LUEGO SOLO DEBO MOVER ESE  OFF
     '    EXCLUSIVAMENTE,,!!
     ''' pasoNota se ajusta en SELECCION DE ZONA PARA TRASPONER NOTAS, Ctrl click izq
     Dim As Integer jpt=1, ind=1,i1=1, comienzo , final, inc,octavaDeAcorde,verticalEnOctavaVacia
     
     ' NA ES EL MAYOR VALOR NUMERICO,
     ' NB EL MENOR VALOR NUMERICO
     ' cant=(1) si pulso flecha UP
     Print #1,"ARRANCA  TRASPONER ROLL !!!!!!!!!!!!!!",trasponer
     If trasponer=0 Then
          Exit Sub
     End If
     
     If DUR=1  Then
        nR= 12 - nsE + (estoyEnOctava -1 ) * 13 ''INDICE DEL VECTOR
     EndIf  
     If cant < 0 Then ' DOWN
          comienzo= NB
          final = NA  -13 '30-01-2022 NA->NA -13
          inc= 1
     End If
     If cant > 0 Then 'UP
          comienzo= NA -13
          final = NB
          inc=  -1
     End If
     Dim As Integer desdet, hastat
     If pasoZona1 > 0 Then
          desdet = pasoZona1
     Else
          desdet=1
     End If
     If pasoZona2 > 0 Then
          hastat = pasoZona2
     Else
          hastat= MaxPos
     End If
     Print #1, " trasponer => desdet hastat comienzo final "; desdet, hastat, comienzo, final
     Dim  As Integer jpt4on,jpt5, jpt3off, jpt2on , i2 'posicion del onoff=2 inicio nota
     Dim As Integer  k2, k2fin, oldjpt,oldind
     ''-----------------COMIENZO FOR-----------------
     For jpt = desdet To hastat  ' eje x posiciones horizontal VAMOS DE IZQUIERDA A DERECHA
          For i1= comienzo To final Step inc ' indice roll nR vertical
               If cant > 0 Then  ' UP
                    ind = i1 + cant
                    ind = ind + sumar(ind)
               End If
               If cant < 0 Then  ' DOWN
                    ind = i1 + cant
                    ind = ind - sumar(ind)
               End If
               ' las notas son nro de semitono 1 a 12 (en creaPenta van de 0 a 11)
               '''Print #1, "jpt,i1 "; jpt,i1
               
               If ( (Roll.trk(jpt,i1).nota >= 0) And Roll.trk(jpt,i1).dur <= 185 ) _
                    Or (Roll.trk(jpt,i1).dur >=0 And Roll.trk(jpt,i1).dur <= 185 ) _
                    Or  Roll.trk(jpt,i1).onoff > 0   Then ' es semitono
                    If Roll.trk(jpt, i1).pb = 201 Then '' cuando traspongo muevo el cifrado ...¿?
                         octavaDeAcorde=1+ (i1-12)/13
                         verticalEnOctavaVacia= 12 + (hasta-2)*13 + octavaDeAcorde - desde
                         If cant> 0 Then
                              Roll.trk(jpt, verticalEnOctavaVacia).nota=Roll.trk(jpt, verticalEnOctavaVacia).nota - 1
                         Else
                              Roll.trk(jpt, verticalEnOctavaVacia).nota=Roll.trk(jpt, verticalEnOctavaVacia).nota + 1
                         End If
                         Continue For
                    End If
                    
                    If ind >= NB And ind <= NA  -13 Then '' vertical
                         If  pasoNota=0  Then    ' no se clickeo sobre una nota especifica ¿¿¿????
                              ' >> 183, N 185 (para ejec si no 1, 2,3,4,5,6,7,8,9)
                              'Print #1,"ENTRO POR PASONOTA=0 " para que mierda era pasoNota? jaja debo documentar
                              ' para mover un off 1 si su on esta en el intervalo, sino no se mueve
                              If  Roll.trk(jpt,i1).onoff = 1   Then
                                   ' busco en el intervalo a izquierda si no alcanzo a  ver el on dentro del intervalo no se mueve el off
                                   BuscoComienzoNota(Roll, desdet, jpt, i1 , jpt2on,cant )
                                   If jpt2on > 0 And jpt2on >= desdet Then
                                        moverDatosenY (Roll, jpt,i1,cant) ' esta en el intervalo se mueve el off 1
                                        jpt2on=0
                                   End If
                              End If
                              ' para mover  un off 2 q esta en rango y su off 1 aunque este fuera de rango
                              If  Roll.trk(jpt,i1).onoff = 2  Or  (Roll.trk(jpt,i1).nota >=1 And Roll.trk(jpt,i1).nota <=12 ) Then ''ESTO SE EJECUTA PRIMERO PORQUE ENCUENTRA LOS ON
                                   Dim As boolean veo=FALSE
                                   ''' DE IZQUIERDA A DERECHA
                                   veo = esNotaLigada (Roll.trk(jpt,i1).dur)
                                   ''       If veo=TRUE Then
                                   ''print #1,"----------------START  000000000000-------04-06-20206----------------------------------"
                                   
                                   ''           Print #1," nota ligada dur ";Roll.trk(jpt,i1).dur
                                   ''       EndIf
                                   ''     Print #1,"es un on dur-> ";Roll.trk(jpt,i1).dur
                                   
                                   moverDatosenY (Roll, jpt,i1,cant) ' MOVIO EL ON
                                   BuscoFinalNota(Roll, hastat, jpt, i1 , jpt3off,0 ,"") 'jpt3off es salida
                                   '  Print #1,"1) jpt3off ";jpt3off
                                   '------------nuevo ---------> 352026
                                   If  jpt3off=1 And veo=TRUE   Then
                                        BuscoFinalNota(Roll, hastat, jpt, i1 , jpt3off,0 ,"LIGADOS")
                                        '   Print #1,"2) jpt3off ";jpt3off
                                        If jpt3off > 1 Then ''   352026
                                             '    Print #1,"comienza loop de ON LIGADOS jpt3off "; jpt3off
                                             jpt5=jpt+1
                                             '   Print #1,"comienza loop de ON LIGADOS jpt5 "; jpt5
                                             Do
                                                  '      |         ' hacer un loop en x ascendente buscanado los on ligados y el ultima no ligado que sean todas on
                                                  '      |         ' sin ningun off1 entre ellas e ir marcandolas para trasponer!
                                                  '                busco notas on ligadas jptLigada es salida mientras no haya un off y las muevo
                                                  BuscoOtrosOn(Roll, jpt5, jpt4on, i1 , jpt3off-1) ' jpt5 es entrada, jpt4on salida
                                                  ''   Print #1,"jpt4on en BuscoOtrosOn  y jpt5 ";jpt4on ,jpt5
                                                  If jpt4on > 0 Then
                                                       Print #1,"jpt5 jpt4on jpt3off-1 "; jpt5, jpt4on, jpt3off-1
                                                       moverDatosenY (Roll, jpt4on,i1,cant) ' jpt4on entrada es donde esta otro on
                                                  End If
                                                  If jpt5 = jpt3off-1 Then
                                                       ''    Print #1,"jpt5 sale de  BuscoOtrosOn ";jpt5
                                                       
                                                       Exit Do
                                                  End If
                                                  jpt5=jpt5+1
                                                  '' fileflush(-1)
                                             Loop
                                        End If
                                   End If
                                   ''print #1,"----------------FIN   000000000000---------------------------------------------"
                                   ''fileflush(-1)
                                   '-------------------fin nuevo sigue igua lno mueve los internos seguir
                                   If jpt3off > 0 And jpt3off > hastat Then ' muevo el off fuera de intevalo
                                        '                  Print #1,"Hay jpt3off > 0 EL ON  TIENE SU OFF fuera DEL INTERVALO SE MUEVE EL OFF dur, nota ";Roll.trk(jpt3off,i1).dur; Roll.trk(jpt3off,i1).nota
                                        moverDatosenY (Roll, jpt3off,i1,cant)
                                        jpt3off=0
                                   End If
                              End If
                              If  Roll.trk(jpt,i1).dur =182 Then
                                   moverDatosenY (Roll, jpt,i1,cant)  ' 04-01-2026
                              End If
                         Else ' se clickeo sobre una nota especifica en el caso de que sea una sola columna
                              '            Print #1,"3 ENTRO POR PASONOTA=ROLL.. "
                              If pasoNota = Roll.trk(jpt,i1).nota And (Roll.trk(jpt,ind).nota=0 Or Roll.trk(jpt,ind).nota=181 )  Then
                                   moverDatosenY (Roll, jpt,i1,cant)
                                   
                              Else
                                   '             Print #1,"4 ENTRO POR PASONOTA=ROLL ELSE "
                                   If Roll.trk(jpt,ind).nota >=1 And Roll.trk(jpt,ind).nota <=12  Then
                                        If cant > 0 Then  ' UP
                                             ind = ind+cant
                                             ind = ind + sumar(ind)
                                        End If
                                        If cant < 0 Then  ' DOWN
                                             ind = ind + cant
                                             ind = ind - sumar(ind)
                                        End If
                                        
                                        If ind > NA -13Then
                                             ind=NA -13
                                        End If
                                        If ind < NB Then
                                             ind=NB
                                        End If
                                        moverDatosenY (Roll, jpt,i1,cant)
                                        
                                   End If
                              End If
                         End If
                    End If
               End If
          Next i1
     Next jpt
     
     ''trasponer=0
     ' para trasponer tracks debo grabar lo cual copia a track los cambios
     ' de ese modo al dar play se escucha los cambios sino solo quedan en Roll
     ' y el play de cancion no lo registra , solo el play de roll lo registraria
     If encancion > 0 Then
          Dim As Integer ubi1=0
          Dim As String no1,no2
          ubi1=InStr(LCase(nombre),".rtk")
          
          If ubi1 >0  Then ' es un track que se edito se graba como track
               GrabarRollaTrack(0,0,"grabartrkcancion")
          End If
          'COPIAR EN MEMORIA LA TRASPOSICION AL TRACK CORRRSPONDIENTE
          
          RollaTrack (Track(), ntk,Roll) ''27-03-2026
     End If
     
     Exit Sub
     
     failtraspo:
     Dim errmsg As String
     Dim As Long er1 = Err()
     If  er1 > 0 Then
          Print #1,"-----------------err trasponerroll-----------------"
          errmsg = "TRASPONERROOLL FAIL Error " & Err & _
          " in function " & *Erfn & _
          " on line " & Erl & " " & ProgError(er1)
          Print #1, errmsg
          Print #1, " jpt i1 jpt2on i2 ";  jpt, i1, jpt2on, i2
          FileFlush (-1)
          Close
          
     End If
     
     
End Sub

Sub trasponerRollOLD( cant As Integer, Roll As inst, encancion As Integer)
     On Local Error GoTo failtraspo
     'AJSUTADO DE NUEVO 11-09-2021 CON EL NUEVO ALGORITMO DE OCTAVAS
     ' adaptado para ticks 06-03-2025
     '-----------------------------------------------
     ' PARA TICKS DEBO IDENTIFICAR ELONOFF=2 MOVERLO CON SU CORRESPONDIENTE ONOFF=1
     ' SI HAY UN ONOFF=1 O SEA FIN DE NOTA, Y NO ESTA EL COMIENZO DE LA NOTA DENTRO DEL
     ' GRUPO O ZONA, ESA NOTA NO SE MUEVE!!
     ' EL INTERVALO DE ZONA COMENZARA EN UNA POSICION O TICKS=X Y FINALIZARA EN OTRA TICKS=Y
     ' EL ALGORITMO SOLO NECESITA CORREGIR LOS FINALES DE NOTA,SERIA SI ENCUENTRO UN FINAL
     ' ONOFF=1 Y ME MUEVO HACIA ATRAS BUSCANDO HORIZONTALMENTE UN ONOFF=2 DE COMIEZNO DE ESA NOTA
     ' ENTONCES SE MUEVE EL FINAL.. SI NO LO ENCUENTRO ESE ONOFF=1 NO SE MUEVE,,
     ' AL REVES SI TENGO UN ONOFF=2 COMIENZO DENTRO DEL RANGO SE MUEVE AUNQUE SU ONOFF=1 O
     'FINAL ESTE FUERA DEL RANGO, PARA ESO DEBO BUSCAR EL ONOFF=1 DE ESA NOTA AUNQUE ESTE MAS
     ' HALLA DEL PASOZONA2 O FINAL DEL GRUPO Y MOVERLO,,,
     ' CONSTRUIR UNA RUTINA QUE BUSQUE COMIENZO DE NOTA SI LE LLEGA UN ONOFF1 Y SI LE LLEGA
     ' UN COMIENZO ONOFF2 QUE BUSQUE SU ONOFF1 Y VER SI ESTA DENTRO DEL GRUPO Y EN CASO QUE NO LO
     ' ESTE MOVERLO DE TODAS FORMAS AUNQUE ESTE MAS HALLA DEL RANGO.
     '------------------------------------------------
     ' 1) FUNCIONA BUSCAR EL ON A IZQUIERDA DADO UN OFF 1 O SEA OFF. <--- LISTO
     ' 2) AHORA FALTA BUSCAR UN OFF 1 A DERECHA DADO UN OFF 2 O SEA ON, EN ESTE  CASO SI LO ENCUENTRO
     '    QUE SE FUE DEL INTERVALO A LA DERECHA SOLO DEBO AGRANDAR EL INTERVALO A LA DERECHA HASTA
     '    ALCANZAR ESE OFF, PERO PODRIAN ENTRAR OTRAS NOTAS. LUEGO SOLO DEBO MOVER ESE  OFF
     '    EXCLUSIVAMENTE,,!!
     ''' pasoNota se ajusta en SELECCION DE ZONA PARA TRASPONER NOTAS, Ctrl click izq
     Dim As Integer jpt=1, ind=1,i1=1, comienzo , final, inc,octavaDeAcorde,verticalEnOctavaVacia, dura
     
     ' NA ES EL MAYOR VALOR NUMERICO,
     ' NB EL MENOR VALOR NUMERICO
     ' cant=(1) si pulso flecha UP
     Print #1,"ARRANCA  TRASPONER ROLL !!!!!!!!!!!!!!",trasponer
     If trasponer=0 Or  cant=0  Then '19-01-2026Then
          Exit Sub
     End If
     
     If cant < 0 Then ' DOWN
          comienzo= NB
          final = NA  -13 '30-01-2022 NA->NA -13
          inc= 1
     End If
     If cant > 0 Then 'UP
          comienzo= NA -13
          final = NB
          inc=  -1
     End If
     Dim As Integer desdet, hastat
     If pasoZona1 > 0 Then
          desdet = pasoZona1
     Else
          desdet=1
     End If
     If pasoZona2 > 0 Then
          hastat = pasoZona2
     Else
          hastat= MaxPos
     End If
     Print #1, " desdet hastat comienzo final "; desdet, hastat, comienzo, final
     Dim  As Integer jpt3, jpt2 , i2 'posicion del onoff=2 inicio nota
     Dim As Integer  k2, k2fin, oldjpt,oldind
     For jpt = desdet To hastat  ' eje x posiciones horizontal
          For i1= comienzo To final Step inc ' indice roll nR vertical
               If cant > 0 Then  ' UP
                    ind = i1 + cant
                    ind = ind + sumar(ind)
               End If
               If cant < 0 Then  ' DOWN
                    ind = i1 + cant
                    ind = ind - sumar(ind)
               End If
               ' las notas son nro de semitono 1 a 12 (en creaPenta van de 0 a 11)
               '''Print #1, "jpt,i1 "; jpt,i1
               
               If ( (Roll.trk(jpt,i1).nota >= 0) And Roll.trk(jpt,i1).dur <= 185 ) _
                    Or (Roll.trk(jpt,i1).dur >=0 And Roll.trk(jpt,i1).dur <= 185 ) _
                    Or  Roll.trk(jpt,i1).onoff > 0   Then ' es semitono
                    If Roll.trk(jpt, i1).pb = 201 Then '' cuando traspongo muevo el cifrado ...¿?
                         octavaDeAcorde=1+ (i1-12)/13
                         verticalEnOctavaVacia= 12 + (hasta-2)*13 + octavaDeAcorde - desde
                         If cant> 0 Then
                              Roll.trk(jpt, verticalEnOctavaVacia).nota=Roll.trk(jpt, verticalEnOctavaVacia).nota - 1
                         Else
                              Roll.trk(jpt, verticalEnOctavaVacia).nota=Roll.trk(jpt, verticalEnOctavaVacia).nota + 1
                         End If
                         Continue For
                    End If
                    
                    If ind >= NB And ind <= NA  -13 Then '' vertical
                         If  pasoNota=0  Then    ' no se clickeo sobre una nota especifica
                              ' >> 183, N 185 (para ejec si no 1, 2,3,4,5,6,7,8,9)
                              'Print #1,"ENTRO POR PASONOTA=0 "
                              ' para mover un off 1 si su on esta en el intervalo, sino no se mueve
                              If  Roll.trk(jpt,i1).onoff = 1   Then
                                   ' busco en el intervalo a izquierda si no alcanzo a  ver el on dentro del intervalo no se mueve el off
                                   BuscoComienzoNota(Roll, desdet, jpt, i1 , jpt2,cant )
                                   If jpt2 > 0 And jpt2 >= desdet Then
                                        moverDatosenY (Roll, jpt,i1,cant) ' esta en el intervalo se mueve el off 1
                                        jpt2=0
                                   End If
                              End If
                              ' para mover  un off 2 q esta en rango y su off 1 aunque este fuera de rango
                              If  Roll.trk(jpt,i1).onoff = 2  Then
                                   moverDatosenY (Roll, jpt,i1,cant)
                                   dura=Roll.trk(jpt,i1).dur
                                   BuscoFinalNotaOLD(Roll, hastat, jpt, i1 , jpt3,dura )
                                   If jpt3 > 0 And jpt3 > hastat Then ' muevo el off fuera de intevalo
                                        '                  Print #1,"Hay jpt3 > 0 EL ON  TIENE SU OFF fuera DEL INTERVALO SE MUEVE EL OFF dur, nota ";Roll.trk(jpt3,i1).dur; Roll.trk(jpt3,i1).nota
                                        moverDatosenY (Roll, jpt3,i1,cant)
                                        jpt3=0
                                   End If
                              End If
                              If  Roll.trk(jpt,i1).dur =182 Then
                                   moverDatosenY (Roll, jpt,i1,cant)  ' 04-01-2026
                              End If
                         Else ' se clickeo sobre una nota especifica en el caso de que sea una sola columna
                              '            Print #1,"3 ENTRO POR PASONOTA=ROLL.. "
                              If pasoNota = Roll.trk(jpt,i1).nota And (Roll.trk(jpt,ind).nota=0 Or Roll.trk(jpt,ind).nota=181 )  Then
                                   moverDatosenY (Roll, jpt,i1,cant)
                                   
                              Else
                                   '             Print #1,"4 ENTRO POR PASONOTA=ROLL ELSE "
                                   If Roll.trk(jpt,ind).nota >=1 And Roll.trk(jpt,ind).nota <=12  Then
                                        If cant > 0 Then  ' UP
                                             ind = ind+cant
                                             ind = ind + sumar(ind)
                                        End If
                                        If cant < 0 Then  ' DOWN
                                             ind = ind + cant
                                             ind = ind - sumar(ind)
                                        End If
                                        
                                        If ind > NA -13Then
                                             ind=NA -13
                                        End If
                                        If ind < NB Then
                                             ind=NB
                                        End If
                                        moverDatosenY (Roll, jpt,i1,cant)
                                        
                                   End If
                              End If
                         End If
                    End If
               End If
          Next i1
     Next jpt
     
     ''trasponer=0
     ' para trasponer tracks debo grabar lo cual copia a track los cambios
     ' de ese modo al dar play se escucha los cambios sino solo quedan en Roll
     ' y el play de cancion no lo registra , solo el play de roll lo registraria
     If encancion > 0 Then
          Dim As Integer ubi1=0
          Dim As String no1,no2
          ubi1=InStr(LCase(nombre),".rtk")
          If ubi1 >0 Then ' es un track que se edito se graba como track
               GrabarRollaTrack(0,0,"grabartrkcancion")
          End If
     End If
     
     Exit Sub
     
     failtraspo:
     Dim errmsg As String
     Dim As Long er1 = Err()
     If  er1 > 0 Then
          Print #1,"-----------------err trasponerroll-----------------"
          errmsg = "TRASPONERROOLL FAIL Error " & Err & _
          " in function " & *Erfn & _
          " on line " & Erl & " " & ProgError(er1)
          Print #1, errmsg
          Print #1, " jpt i1 jpt2 i2 ";  jpt, i1, jpt2, i2
          FileFlush (-1)
          Close
          
     End If
     
     
End Sub

'-----------------------------
Sub trasponerGrupo( cant As Integer, Roll As inst, encancion As Integer,X1 As Integer , X2 As Integer)
     ' POR AHORA HICE QUE MUEVA SOLO UN ONOFF2, SI AGRANDO EN X Y LE DOY CLICK A VARIOS
     ' VOLVERA A GRUPO PERO OVERIA TODO A UN MISMA LINEA.,,,PIERDE EL SENTIDO ,,,,MMM
     ' Que es: el grupo es una seleccion puntual de notas que van a trasponerse se clickea
     ' cada una y el resto no se toca...
     ' cant-> cantidad de saltos en vertical Y
     ' ANDA BIEN, ES EQUIVALENTE EMPIEZA EN EL EXTREMO QUE ATACA BAJANDO LA POSICION
     ' DE LA COPIA ES LO MISMO PERO INVERTIDO FUNCIONA IGUAL, LO IMPORTANE DEL CAMBIO
     ' FUE EN LA SUBRUTUNA SUMAR COMO EL VECTOR EMPIEZA DE CERO 0, EL ESPACIO ENTRE
     ' OCTAVAS NO QUEDA MULTIPLO DE 13 ERGO LE SUMO 1 AHORA,,,ANTES DE HACER EL MOD 13
     ' 31-01-2022 CORREGIDO EN BASE A tRASPONERROLL SEGUN OCTAVA NUEVA TIENE SOLO UN
     ' SOLO TRASPONE DENTRO DE LA MISMA OCTAVA HAY QUE VER SI PODEMOS HACER LO MISMO
     ' QUE CON TRASPONERROLL Y MOVER A OTROS OCTAVAS....
     ' falla en los off 1 del final y comienzo creo
     Print #1,"ARRANCA TRASPONER GRUPO"; cant
     Dim As Integer  Xj, ind,i1=1, Y1 , Y2, inc,b1=0, marca,jpt3,dura
     
     ' NA ES EL MAYOR VALOR NUMERICO,
     ' NB EL MENOR VALOR NUMERICO
     ' cant=(-1) si pulso flecha DOWN
     If cant=0 Then Exit Sub EndIf '19-01-2026
     
     If cant < 0 Then ' DOWN
          Y1= NB
          Y2 = NA -13
          inc= 1
     End If
     If cant > 0 Then 'UP
          Y1= NA -13
          Y2 = NB
          inc=  -1
     End If
     
     
     If X1=0 Then   X1=1 EndIf
     If X2=0 Then   X2= MaxPos EndIf
     Print #1,"trasponerGrupo X1 "; X1
     Print #1,"trasponerGrupo X2 "; X2
     Print #1,"trasponerGrupo Y1 "; Y1
     Print #1,"trasponerGrupo Y2 "; Y2
     
     
     ' 30-01-2022 CORREGIDO en base a la verion ROLLMUSIC-0.1.0.0.0-U-TRACKS
     For Xj = X1 To X2
          For i1= Y1 To Y2 Step inc
               If cant > 0 Then  ' UP
                    ind = i1 + cant  ' ind es a donde muevo
                    ind = ind + sumar(ind)
               End If
               
               If cant < 0 Then  ' DOWN
                    ind = i1+cant
                    ind = ind - sumar(ind)
               End If
                    '''''''' Print #1,"Xj , i1 "; Xj;" ",i1
               If (Roll.trk(Xj, i1).nota > 12 And Roll.trk(Xj, i1).nota < 25) And (Roll.trk(Xj, i1).dur <> 183)Then
                    If ind >= NB And ind <= NA -13 Then
                         marca=Roll.trk(Xj,i1).nota
                         If marca >= 13 And marca <= 24   And (Roll.trk(Xj,ind).nota=0 Or Roll.trk(Xj,ind).nota=181 )  Then
                              Roll.trk(Xj,ind).nota =  Roll.trk(Xj,i1).nota - 12
                              indXjreset=indXjreset+1
                              
                              Xjreset(indXjreset,1)=Xj : Xjreset(indXjreset,2)=ind
                              Roll.trk(Xj,ind).dur  =  Roll.trk(Xj,i1).dur
                              Roll.trk(Xj,ind).vol  =  Roll.trk(Xj,i1).vol
                              Roll.trk(Xj,ind).pan  =  Roll.trk(Xj,i1).pan
                              Roll.trk(Xj,ind).pb   =  Roll.trk(Xj,i1).pb
                              Roll.trk(Xj,ind).inst =  Roll.trk(Xj,i1).inst
                              Roll.trk(Xj,ind).onoff = Roll.trk(Xj,i1).onoff
                              ' ----MOVER EL OFF1 EN BASE AL  OFF2 Y SU DURACION, mueve para la ultima nota corregir!!!
                              dura=Roll.trk(Xj,i1).dur
                              BuscoFinalNotaOLD(Roll, X2, Xj, i1 , jpt3,dura )
                              If jpt3 > 0 Then ' muevo el off
                                   '                Print #1,"Hay jpt3 > 0 EL ON  TIENE SU OFF"
                                   moverDatosenY (Roll, jpt3,i1,cant)
                                   jpt3=0
                              End If
                              '---------------
                              '     abrirPortoutEjec(100)
                              '     noteon(cubyte(PianoNota),60,1,0,1)
                              '     noteoff(60,1,0,1)
                              '     ''duracion(Timer, (60/tiempoPatron) / FactortiempoPatron)
                              '     duracion(Timer, relDur(Roll.trk(Xj,ind).dur) )
                              Roll.trk(Xj,i1).nota = 181
                              Roll.trk(Xj,i1).dur  = 0
                              Roll.trk(Xj,i1).vol  = 0
                              Roll.trk(Xj,i1).pan  = 0
                              Roll.trk(Xj,i1).pb   = 0
                              Roll.trk(Xj,i1).inst = 0
                              Roll.trk(Xj,i1).onoff = 0
                              
                         Else
                              'If Roll.trk(Xj,ind).nota >=1 And Roll.trk(Xj,ind).nota <=12  Then
                              If cant > 0 Then  ' UP
                                   ind = ind + cant
                                   ind = ind + sumar(ind)
                              End If
                              
                              If cant < 0 Then  ' DOWN
                                   ind = ind + cant
                                   ind = ind - sumar(ind)
                              End If
                              
                              If ind > NA -13 Then
                                   ind=NA -13
                              End If
                              If ind < NB Then
                                   ind=NB
                              End If
                         End If
                    End If
               End If
          Next i1
     Next Xj
     ' para trasponer tracks debo grabar lo cual copia a track los cambios
     ' de ese modo al dar play se escuch also cambios sino solo quedan en Roll
     ' y el play de cancion no lo registra , solo el play de roll lo registraria
     If encancion > 0 Then
          ' print #1,"en trasponer grupo graba track traspuesto"
          Dim As Integer ubi1=0,ubi2=0
          Dim As String no1,no2
          ubi1=InStr(LCase(nombre),".rtk")
          If ubi1 >0  Then ' es un track que se edito se graba como track
               GrabarRollaTrack(0,0,"grabartrkcancion")
          End If
     End If
     
     
     ''trasponer=0
End Sub


'''///////// PARA COPIAR O MOVER HORIZONTALMENTE /////////////
'///////////////////////////////////////////////////////////////
' PARA COPIAR O MOVER HORIZONTALMENTE RUTINAS INDEPENDIENTES
Sub moverBuscoComienzoNota(Roll As inst, desdet As Integer, jpt As Integer, i1 As Integer, ByRef jpt2 As Integer, cant As Integer  )
     'buscamos onoff=2 , dada la posicion de un onoff=1 dentro del rango
     'jpt, i1  es la posicion de entrada del onoff=1 son fijas
     'jpt2 , i2 la salida si existe de onoff=2 ,si existe todo se traspone
     ' jpt es el eje x horizontal, i1 el vertical
     ' barremos el horizontal desde jpt hacia valores mas pequeños vamos a la izquierda
     ' O PODEMOS IR DESDE IZQUIERDA HASTA EL OFF 1 ES IGUAL
     '----- NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA
     ' NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA NO ANDA
     '  NO ANDA  NO DETECTA EL ONOFF=2!!!!! UNA MIERDA YA NO SE QUE PASA
     Print #1,"-------------------------------------------------------"
     Print #1, " ENTRA BUSCOCOMIENZONOTA CANT ";cant
     Dim As Integer kx, ky
     Print #1,"Entra Busco ON el off1 esta en jpt,  i1 ", jpt, i1
     Print #1,"ENTRO UN OFF1 ? EN IN1 ";Roll.trk (jpt,i1).onoff
     
     Dim ind As Integer
     jpt2=0
     If cant > 0 Then  ' UP  'este  cant no es el delta de zona es para trasponer flecha arriba abajo
          ind = i1 + cant
          ind = ind + sumar(ind)
     End If
     If cant < 0 Then  ' DOWN
          ind = i1 + cant
          ind = ind - sumar(ind)
     End If
     Dim As Integer NP
     NP=i1 - restar (i1)
     If cant=0 Then
          ind=i1
          ind = ind + sumar(ind)
     End If
     Print #1, "i1 ind NP ", i1, ind, NP
     Print #1,"desdet "; desdet ; " hasta jpt ";jpt
     For kx =jpt To desdet Step -1    ' desde el off1 hasta pasozona1 retrocedemos es lo mismo
          ''Print #1,"kx : ";kx;" onoff: "; Roll.trk (kx,ind).onoff; " ind: "; ind; " NP: ";NP
          If Roll.trk (kx,ind).onoff > 0  Then
               Print #1,"kx Roll.trk (kx,ind).onoff ";kx;" ";Roll.trk (kx,ind).onoff
               Print #1,"kx Roll.trk (kx,ind).dur   ";kx;" ";Roll.trk (kx,ind).dur
          End If
          
          If  Roll.trk (kx,ind).onoff = 2 Then
               Print #1,"//encontro un ON// jpt2 ind  ";kx,ind
               jpt2=kx
               Print #1,"encontro on jpt2 ",jpt2
               Exit For
          End If
     Next kx
     
     Print #1,"sale BuscoComienzoNota Busco ON  jpt2 ind ",jpt2,ind
     If jpt2=0 Then
          Print #1,"No encuentra el onof 2 que esta adentro???? !!!!"
     Else
          Print #1,"//encontro un ON// jpt2 ind  ";kx,ind
     End If
End Sub

Sub moverBuscoFinalNota   (Roll As inst, hastat As Integer, UBION As Integer, i1 As Integer, ByRef UBIOFF As Integer,  dura As Integer, funcion As string)
     Print #1,"-------------------------------------------------------"
     
     
     Dim As Integer kx
     Print #1,"mover Entra Busco OFF del ON recibido,, hastat ,UBION,  i1 ",hastat, UBION, i1
     ' el on si esta en el intervalo se mueve si o si
     ' solo debo detectar 1ero que el off esta fuera del intervalo y 2do ir mas halla
     ' en contrar el off y trasponerlo junto al ON que se mueve si o si,
     
     Dim  As Integer durv, limite
     If dura > 0 And dura <> 185 Then
          durv=DurXTick(dura) ' FIX 0.337
          limite=UBION+ durv +1 ' FIX 0.337
     End If
     If dura=185 Then
          limite=MaxPos ' 20-01-2026 2 redondas
     End If
     ' es ilogico con limite funciona quiere  decir que barre dos veces la misma nota ON
     ' no entiendo si barre hasta MaxPos mueve mas off1 por fuera de la zona y mucho mas halla!!!
     ' asi funciona no le busques la logica jajjaaja
     If MaxPos > UBION +PPQN Then
          UBIOFF=UBION +PPQN
     Else
          UBIOFF=MaxPos-6
     End If
     
     For kx = UBION To MaxPos
          If  Roll.trk (kx,i1).onoff = 1 Then '''And Roll.trk (kx,i1).dur > 0 Then
               '  Print #1,"//encontro un OFF// jpt3 i1  ";kx,i1
               UBIOFF=kx
               ' If jpt3 <= hastat And funcion <> "mover" Then
               '    jpt3=1 'esta en el rango
               ' EndIf
               Exit For    '23-12-2025
          End If
     Next kx
     
     
End Sub
Sub  MoverSecUnaDur(direccion As Integer )
'09-11-2026 AGREGAMOS QUE EL MOVIMIENTO SEA SOLO DENTRO DE UNA ZONA DADA
' POR EJEMPLO TENEMOS UN VACIO EN LA SECUENCIA Y QUEREMOS LLENAR ESE VACIO MOVIENDO
' LA 2DA PARTE DE LA SECUENCIA HACIA IZQUIERDA ..
Print #1,"MoverSecUnaDur dureccion "; direccion
Dim As Integer y1,x1,ticks ,y2, hayfin
ticks=DurXTick(DUR)
Print #1,"MOVIVENDO TICKS ";ticks
If ticks=0 Then ticks=12
''a ticks le resto algo para que tome desde la ziaquierda del comienzo de los datos a mover
''ticks=ticks 
Print #1,"MOIVENDO TICKS ajustado ";ticks
If direccion= 1 Then  ''derecha
  For x1 = PmTk(ntk).MaxPos+6 To posicion Step -1
     For y1=NB To NA
       Roll.Trk(x1+ticks,y1).nota  =Roll.Trk(x1,y1).nota
       Roll.Trk(x1+ticks,y1).dur   =Roll.Trk(x1,y1).dur
       Roll.Trk(x1+ticks,y1).vol   =Roll.Trk(x1,y1).vol
       Roll.Trk(x1+ticks,y1).pan   =Roll.Trk(x1,y1).pan
       Roll.Trk(x1+ticks,y1).pb    =Roll.Trk(x1,y1).pb
       Roll.Trk(x1+ticks,y1).inst  =Roll.Trk(x1,y1).inst
       Roll.Trk(x1+ticks,y1).onoff =Roll.Trk(x1,y1).onoff

            Roll.trk(X1,y1).nota = 181
            Roll.trk(X1,y1).dur  = 0
            Roll.trk(X1,y1).vol  = 0
            Roll.trk(X1,y1).pan  = 0
            Roll.trk(X1,y1).pb   = 0
            Roll.trk(X1,y1).inst = 0
            Roll.trk(X1,y1).onoff = 0
    Next y1 
  Next x1
pmTk(ntk).MaxPos=pmTk(ntk).MaxPos + ticks
MaxPos=pmTk(ntk).MaxPos

EndIf
''///////////// TAMBIEN SACA UN VACIO EN MEDIO DE UNA SECUENCIA EN FORMA EXACTA   
If direccion= 0 Then  ' izquierda EXACTITUD AUTOMATIZADA PARA QUE NO PISE EL > DE LO QUE HAY
 Do ''par ano pisarel ultimo off=1 del pedazo de sec anterior
   For y2=NB To NA
     If Roll.Trk(posicion,y2).onoff =1 Then
        hayfin=1 
        Exit For
     EndIf    
   Next y2  
     
''entonces mientras este en medio de una nota sigue el loop
   If hayfin=1 Then 
     posicion=posicion+1
     For x1 = 	posicion To PmTk(ntk).MaxPos+6
       For y1=NB To NA 
        Roll.Trk(x1,y1).nota=Roll.Trk(x1+ticks,y1).nota
        Roll.Trk(x1,y1).dur =Roll.Trk(x1+ticks,y1).dur
        Roll.Trk(x1,y1).vol =Roll.Trk(x1+ticks,y1).vol
        Roll.Trk(x1,y1).pan =Roll.Trk(x1+ticks,y1).pan
        Roll.Trk(x1,y1).pb  =Roll.Trk(x1+ticks,y1).pb
        Roll.Trk(x1,y1).inst=Roll.Trk(x1+ticks,y1).inst
        Roll.Trk(x1,y1).onoff=Roll.Trk(x1+ticks,y1).onoff

            Roll.trk(X1+ticks,y1).nota = 181
            Roll.trk(X1+ticks,y1).dur  = 0
            Roll.trk(X1+ticks,y1).vol  = 0
            Roll.trk(X1+ticks,y1).pan  = 0
            Roll.trk(X1+ticks,y1).pb   = 0
            Roll.trk(X1+ticks,y1).inst = 0
            Roll.trk(X1+ticks,y1).onoff = 0
       Next y1 
     Next x1
     Exit  Do
   End if
   If hayfin=0 Then
     posicion=posicion+1
   EndIf  
 Loop  
EndIf

End Sub
Sub moverSecuenciaUnaDuracionPulsada (ByRef smov As integer)
'desplazr toda la secuencia hacia la derecha o izquierda
Dim  As Boolean teclaAhoraDer, teclaAntesDer,teclaAhoraIzq, teclaAntesIzq,teclaAhoraEsc, teclaAntesEsc 
'' esta forma de capturar las teclas la usareos en todo el programa en otra version, as iejecutamos
''una sola vez cada comando ell RollLoop , el asunto sera separar o no los pulsos hacia las teclas
'' de RollLoop y de la ventana de Control....
 Do 
  teclaAhoraDer=MultiKey (SC_RIGHT)
  If teclaAhoraDer = True And teclaAntesDer = False Then
       Print #1, "¡Comando ejecutado una sola vez Der!"
       MoverSecUnaDur(1) ' una dur a derecha 
       Exit Do   
  End If
  teclaAntesDer = teclaAhoraDer 

 TeclaAhoraIzq = MultiKey (SC_LEFT) 
  
  If teclaAhoraIzq = True And teclaAntesIzq = False Then
       Print #1, "¡Comando ejecutado una sola vez Izq!"
       MoverSecUnaDur(0)  'una dur a izq
       Exit Do  
  End If
  teclaAntesIzq = teclaAhoraIzq
'--------salida 
 TeclaAhoraEsc = (MultiKey (SC_Q) <> 0 )
  
  If teclaAhoraEsc = True And teclaAntesEsc = False Then
       Print #1, "¡Comando ejecutado una sola vez Izq!"
       smov=0
       Exit Do
  Else
       smov=1 
       Exit Do   
  End If
  teclaAntesEsc = teclaAhoraEsc


 Loop Until TeclaAhoraEsc=TRUE
End Sub
'-------------------
Sub moverZonaRoll(posinueva As Integer, Roll As inst,posivieja As Integer, ByRef D1 As Integer )
     'If D1 > 0 And D1 > MaxPos And numero > 0 Then 'copia n veces
     ' D1=0
     'EndIf
     ' posinueva  es donde hace mos click para copiar CTRL-C + click o mover CTRL-M + click
     ' posivieja es pasozona1
     ' EMPEZO A ANDAR  DE NUEVO REPITA LA COPIA VARIAS  VECES USAR CON AUDIO LA DE 3 SEP ROLL
     ' DAR CLICK DESPUES DE FINA LDE MAXPOS MAS DE 1300 MAS O MENOS SEGUIR
     Print #1, " ENTRA MOVERZONAROLL 0.35107"
     Print #1, " posinueva, MaxPos, D1 ",posinueva, MaxPos,D1
     
     Dim As Integer jpt=1, i1=1, inc=0 ,b1=0,cant=0, maxp=0, deltainc
     ' NA ES EL MAYOR VALOR NUMERICO,
     ' NB EL MENOR VALOR NUMERICO
     ' revision hay que mover desde la ultima hasta la actual al reves
     ' sino perdimos las notas.....13-11-2021
     
     Dim As Integer desdet, hastat
     'pasoZona1 y pasoZona2 globales que se ajustan al elegir la zona por el ucuario ctrl-click dos veces
     If posivieja > 0 Then
          desdet = posivieja
     Else
          desdet=1
          posivieja=1
     End If
     ''posivieja es pasozona1
     If pasoZona2 > 0 Then
          hastat = pasoZona2
     Else
          hastat= MaxPos
          pasoZona2=MaxPos
     End If
     
     ' tener en cuenta que pasozona1 es la misma que posinueva
     
     cant = pasoZona2 - pasoZona1 +2'delta original horizontal
     
     ' sitio donde se copia o mueve indicePos en main
     MaxPosOrig=MaxPos' guarda la maxPos original del archivo no coincide con el 182 ojo
     Dim As integer  FinSecOrig
     ' es el tamaño del vector no de la secuencia
     
     'Print #1, "MaxPosOrig ", MaxPosOrig
     'Print #1, "posinueva >= MaxposOrig ",posinueva, MaxposOrig
     '                                   |
     '___________________________________v_________
     ' -----1|    2|-------end||-----maxposOld----+posinueva
     ' -----        -------end||------------------1|     |2----->
     
     '1) mover mas halla de || el fin de secuencia pero si/no del archivo..ojo
     ' posinueva puede estar entre || y maxposOLD o mayor que maxPosOld
     
     Dim As Integer  vertical=0 ,finalsec, jpt2=1, jpt3=1,NP, jptx,jpt3Old,largoRoll
     Dim As Integer cnton,cntoff,primeronzona, primerdeltaon,UBION,UBIOFF,dura,deltaOff1,finalnuevo,finalnuevoMayor,i1mayor
     '///////////// MAYOR A MAXPOS //////////////////////////////
     'A) DETERMINO la maxpos real de la secuencia donde esta el 182 || FIN SECUENCIA Y LA BORRO
     FinSecOrig=0
     For jpt=MaxPosOrig  To 1 Step -1  ''voy buscando el 182 a izquierda
          For i1 = NB To NA
               If  Roll.trk(jpt,i1).dur  = 182 Or Roll.trk(jpt,i1).onoff = 1 Or Roll.trk(jpt,i1).onoff = 2 Then
                    If Roll.trk(jpt,i1).dur  = 182 Then
                         Roll.trk(jpt,i1).dur =0
                         FinSecOrig=jpt-6 ' estaba sin el 6
                         MaxposOrig=jpt ' no estaba
                         Exit For,For
                    End If
                    If Roll.trk(jpt,i1).onoff = 1 Then
                         FinSecOrig=jpt ' tenia + 6
                         MaxposOrig=FinSecOrig+6 'nue
                         MaxPos=MaxposOrig    'nue
                         pmTk(0).MaxPos=MaxPos  'nue
                         
                         Exit For,For
                    End If
                    If Roll.trk(jpt,i1).onoff = 2 Then
                         FinSecOrig=jpt +PPQN ' decia 6
                         Roll.trk(jpt+PPQN,i1).dur  = 183 ' agregamos el off1 inexistente
                         Roll.trk(jpt+PPQN,i1).onoff  = 1 'nue
                         FinSecOrig=jpt+PPQN  ' nue
                         MaxposOrig=FinSecOrig+6 'nue
                         MaxPos=MaxposOrig 'nue
                         pmTk(0).MaxPos=MaxPos  'nue
                         
                         Exit For,For
                    End If
               End If
          Next i1
     Next jpt
     '   Print #1,"FinSecOrig ";FinSecOrig
     '  Print #1,"MaxPosOrig old ";MaxPosOrig
     MaxPosOrig=FinSecOrig+6
     MaxPos=MaxposOrig+1:Sleep 5
     If posinueva >= MaxposOrig Then 'mover mas halla de maxpos..
          '---------------------------------------------------------
          '2) VEO SI SE PASA DE TAMAÑO AL VECTOR
          MaxPos=posinueva + cant 'faltaria el off1 a derecha deltainc
          pmTk(0).MaxPos=MaxPos ''31-5-2026
          'Print #1,"==>>> inc posinueva cant MaxPos "; inc;" ";posinueva;" "; cant;" "; MaxPos
          'Print #1,"===>> inc - cant "; inc -cant
          'Print #1,"ENTRA POR  derecha ahora posinueva "; posinueva
          Dim As Integer largoredim=0,DOSREDONDAS=384*2
          If numero > 0 Then
               largoredim=MaxPos + (cant +DOSREDONDAS )
          Else
               largoredim=MaxPos
          End If
          largoRoll=   UBound(Roll.trk, 1)
          '    Print #1,"/////LARGO ROLL ORIGINAL UBOUND ", largoRoll
          
          If largoredim > largoRoll Then
               '   Print #1,"SE EXEDIO EL LIMITE DEL VECTOR HAY QUE AGRANDAR"
               ReDim Preserve (Roll.trk ) (1 To MaxPos + DOSREDONDAS,NB To NA)
               ReDim Preserve compas(1 To MaxPos + DOSREDONDAS)
               ReDim Preserve (RollAux.trk) (1 To MaxPos + DOSREDONDAS, NB To NA)
               ReDim Preserve (Track(ntk).trk)(1 To MaxPos + DOSREDONDAS,1 To lim3)
               Print #1,"moverzonaRoll Redim exitoso"
               '  ACONDICIONAMIENTO DEL TROZO DE VECTOR AGREGADO, NO HACE FALTA ESTO CREO
               ' ESTA TODO EN CERO Y LISTO O NO?
               For jpt=MaxPosOrig  To MaxPos
                    For i1 = NB To NA
                         Roll.trk(jpt,i1).dur  = 0
                         Roll.trk(jpt,i1).nota = 181
                    Next i1
               Next jpt
               
          End If
          ' 2) DADO UN ON EN EL INTERVALO BUSCAR SU OFF1 AMBOS SE MOVERAN PORQUE EL ON ESTA EN EL INTERVALO
          For  i1= NB To NA ' vertical nb na
               For UBION=desdet To hastat ' busco finales
                    'MARCAMOS LOS ON Y OFF DENTRO DEL INTERVALO, MARCAMOS Y COPIAMOS LOS OFF FUERA DEL INTERVALO
                    If Roll.trk(UBION,i1).onoff = 2 And UBION >= desdet And UBION <= hastat  Then
                         'busco si su off1 esta en el rango si no lo esta lo muevo tambien
                         '        Print #1,"ubion onoff ",UBION, Roll.trk(UBION,i1).onoff
                         Roll.trk(UBION,i1).onoff = 4
                         'Print #1,"-------------------------------------------------------"
                         '         Print #1,"BUSCO SU OFF1 "
                         
                         UBIOFF=1 '
                         dura=Roll.trk(UBION,i1).dur
                         '         Print #1,"ubion ", UBION
                         '         Print #1,"dura ", dura
                         '         Print #1,"i1 ", i1
                         '         Print #1,"hastat ", hastat
                         finalnuevo=0
                         moverBuscoFinalNota (Roll, hastat, UBION, i1 , UBIOFF, dura, "")
                         
                         '         Print #1,"final Nota UBIOFF, i1 ", UBIOFF, i1
                         ' OFF1 FUERA DEL INTERVALO A DERECHA
                         If UBIOFF > 1 Then
                              If UBIOFF > hastat Then 'atrapa el 1ero solamente
                                   deltaOff1=UBIOFF-hastat
                                   finalnuevo=posinueva + cant +deltaOff1
                                   If finalnuevo > finalnuevoMayor Then
                                        finalnuevoMayor = finalnuevo
                                        i1mayor= i1
                                   End If
                                   'Print #1,"finalnuevo QUE HACE CANCELAR "; finalnuevo ' 1641
                                   'Print #1,"LIMITE DEL ARCHIVO FISICO ",UBound(Roll.trk, 1) ' 1623
                                   If maxp=0 Then
                                        D1=deltaOff1 ' deberia buscar la mayor
                                        'Print #1, "3)) ///// DELTA UNO D1 deltaOff1 ",D1
                                        maxp=1
                                   End If
                                   Roll.trk(finalnuevoMayor,i1Mayor).nota = Roll.trk(UBIOFF,i1).nota
                                   Roll.trk(finalnuevoMayor,i1Mayor).dur  = Roll.trk(UBIOFF,i1).dur  ' aca deberia haber un 183
                                   'Print #1,"ESTO DEBERIA SER 183 FINAL OFF1 > -> ",Roll.trk(UBIOFF,i1).dur
                                   Roll.trk(finalnuevoMayor,i1Mayor).vol  = Roll.trk(UBIOFF,i1).vol
                                   Roll.trk(finalnuevoMayor,i1Mayor).pan  = Roll.trk(UBIOFF,i1).pan
                                   Roll.trk(finalnuevoMayor,i1Mayor).pb   = Roll.trk(UBIOFF,i1).pb
                                   Roll.trk(finalnuevoMayor,i1Mayor).inst = Roll.trk(UBIOFF,i1).inst
                                   Roll.trk(finalnuevoMayor,i1Mayor).onoff = Roll.trk(UBIOFF,i1).onoff ''sigue en 1 no 3
                                   '   If TOPE=0 Then 'SOLO EL MAS A  DERECHA SE MARCA COMO FIN SEC
                                   '      Roll.trk(finalnuevo+deltaOff1+6,i1).dur  = 182
                                   '      TOPE=1
                                   '   EndIf
                                   cntoff=cntoff+1
                                   'Print #1, "CNTOFF ";  cntoff
                                   If moverZona=1  Then
                                        Roll.trk(UBIOFF,i1).nota= 181
                                        Roll.trk(UBIOFF,i1).dur =0 '
                                        Roll.trk(UBIOFF,i1).vol =0
                                        Roll.trk(UBIOFF,i1).pan =0
                                        Roll.trk(UBIOFF,i1).pb  =0
                                        Roll.trk(UBIOFF,i1).inst=0
                                        Roll.trk(UBIOFF,i1).onoff=0
                                   End If
                                   
                                   
                              End If
                              ' borrado del off1 si muevo
                              ' OFF1 DENTRO DEL INTERVALO
                              If  UBIOFF >desdet  And UBIOFF <=hastat Then
                                   Roll.trk(UBIOff,i1).onoff = 3
                                   finalnuevo=posinueva + cant
                              End If
                         End If
                    End If
               Next UBION
          Next i1
          ' SI UN OFF1 TIENE SU ON FUERA DEL INTERVALO NO SE MUEVE QUEDARA EN 1 EL ONOFF
          ' TODAVIA NO SE LO TOCO
          
          '---------
          ''Print #1," finalnuevo, i1, UBIOFF, desdet "; finalnuevo, i1, UBIOFF, desdet
          'finalnuevo se hace cero porque mierda
          ''fileflush (1)
          
          '' COPIA GENERAL DENTRO DEL INTERVALO copia todo
          '' USAMOS UBION PERO NO SIGNIFICA NADA MO VEMOS TODO ON Y OFF MARCADOS
          Dim incre As Integer
          For  i1= NB To NA ' vertical nb na
               For UBION=desdet To hastat ' busco finales
                    incre=UBION- desdet
                    If  (Roll.trk(UBION,i1).onoff = 4 Or Roll.trk(UBION,i1).onoff = 3 )  And UBION >= desdet And UBION <= hastat Then
                         Roll.trk(posinueva+incre,i1).nota = Roll.trk(UBION,i1).nota
                         Roll.trk(posinueva+incre,i1).dur  = Roll.trk(UBION,i1).dur
                         Roll.trk(posinueva+incre,i1).vol  = Roll.trk(UBION,i1).vol
                         Roll.trk(posinueva+incre,i1).pan  = Roll.trk(UBION,i1).pan
                         Roll.trk(posinueva+incre,i1).pb   = Roll.trk(UBION,i1).pb
                         Roll.trk(posinueva+incre,i1).inst = Roll.trk(UBION,i1).inst
                         Roll.trk(posinueva+incre,i1).onoff = Roll.trk(UBION,i1).onoff
                         If Roll.trk(posinueva+incre,i1).onoff = 4  Then
                              If vertical=0 And i1mayor=0 Then
                                   vertical=i1 ' este semitono me indicara el semitono del ultimo off1
                              Else
                                   vertical=i1mayor
                              End If
                              ' es el ultimo porque entro por derecha de la zona y es el semitono del off1 que corresponde a un off2 dentro
                              ' de la zona y el off1 puede estar fuera de la zona y a derecha de ella.
                              Roll.trk(posinueva+incre,i1).onoff = 2 ' la copia lo normalizamos
                              If moverzona=0 Then
                                   Roll.trk(UBION,i1).onoff=2 ' lo dejamos como antes el original porque no se mueve
                              Else
                                   Roll.trk(UBION,i1).nota = 181
                                   Roll.trk(UBION,i1).dur  = 0
                                   Roll.trk(UBION,i1).vol  = 0
                                   Roll.trk(UBION,i1).pan  = 0
                                   Roll.trk(UBION,i1).pb   = 0
                                   Roll.trk(UBION,i1).inst = 0
                                   Roll.trk(UBION,i1).onoff = 0
                              End If
                         End If
                         If Roll.trk(posinueva+incre,i1).onoff = 3  Then
                              Roll.trk(posinueva+incre,i1).onoff = 1 ' noramalizamos LA COPIA
                              If moverzona=0 Then
                                   Roll.trk(UBION,i1).onoff=1 ' normalizamos la original
                              Else 'borramos la original
                                   Roll.trk(UBION,i1).nota = 181
                                   Roll.trk(UBION,i1).dur  = 0
                                   Roll.trk(UBION,i1).vol  = 0
                                   Roll.trk(UBION,i1).pan  = 0
                                   Roll.trk(UBION,i1).pb   = 0
                                   Roll.trk(UBION,i1).inst = 0
                                   Roll.trk(UBION,i1).onoff = 0
                                   
                              End If
                         End If
                    End If
                    '--------
                    
                    ' BORRADO GENERAL
                    '  Print #1,"i1,ind Roll.trk(i1,ind).nota ",i1, ind, Roll.trk(ind,i1).nota
                    '       If moverZona=1 And UBION >= desdet And UBION<=hastat Then ' borro original
                    '          If Roll.trk(posinueva+incre,i1).onoff = 1 Then
                    '          Else
                    '            Roll.trk(UBION,i1).nota = 181
                    '            Roll.trk(UBION,i1).dur  = 0
                    '            Roll.trk(UBION,i1).vol  = 0
                    '            Roll.trk(UBION,i1).pan  = 0
                    '            Roll.trk(UBION,i1).pb   = 0
                    '            Roll.trk(UBION,i1).inst = 0
                    '            Roll.trk(UBION,i1).onoff = 0 ' ES ACA DONDE SE BORRA EL ULTIMO OFF1 DE LA SECUENCIA
                    '          EndIf
                    '       EndIf
                    
               Next UBION
          Next i1
          
          'borro finalsec
          'si la posicion donde copio es mayor a MaxPos, debo llenar el espacio entre MAXPOSREAL y
          'el punto inicial de copia con 0 y 181 para dur y Nota repectivamente
          ' Print #1,"inicioind  MAXPOSREAL ",posinueva , MAXPOSREAL
          '
          ' Print #1,"MAXPOSREAL, inicioind ", MAXPOSREAL, inicioind
          'recordar que a MAxpos le agrego 6 para poner el fin de secuencia pero nos se cualeslos hice asi je
          ' BORRAMOS EL INTERVALO ENTRE MAXPOSREAL Y POSINUEVA
          For  i1= NB To NA
               For UBIOFF=MaxPosOrig  To posinueva -1
                    If Roll.trk(UBIOFF,i1).onoff=1 Or Roll.trk(UBIOFF,i1).onoff=2 Then
                         Continue For
                    End If
                    Roll.trk(UBIOFF,i1).nota = 181
                    Roll.trk(UBIOFF,i1).dur  = 0
                    Roll.trk(UBIOFF,i1).vol  = 0
                    Roll.trk(UBIOFF,i1).pan  = 0
                    Roll.trk(UBIOFF,i1).pb   = 0
                    Roll.trk(UBIOFF,i1).inst = 0
                    Roll.trk(UBIOFF,i1).onoff = 0 ' NO ES ACA
               Next UBIOFF
          Next i1
          
          ' luego debo agregar el fin de secuencia en posinueva + cant +1
          ' debo saber cual fue la ultima nota con off1 para ponerle al lafo el 182 fin secuencia
          ' limpio las 6 posiciones ultimas y le pongo el final de secuencia
          ''D1=deltaOff1 + primerdeltaon '''+1
          ''' MaxPos = finalnuevoMayor +6  orig
          '' UBIOFF=Maxpos  ''' + deltaOff1+6 orig
          If finalnuevoMayor > 0 Then 'no estaba
               MaxPos = finalnuevoMayor +6 'no estaba
          Else
               MaxPos=posinueva + cant +6'finsecuencia en realidad no estaba
          End If
          UBIOFF=Maxpos ''''+6*numero ' esto solo si no hay 182
          ' aca suponeque el 182 esta en posinueva viene del FOR UBIOFF ! muy debil la cosa
          For  i1= NB To NA
               Roll.trk(UBIOFF,i1).nota = 181
               Roll.trk(UBIOFF,i1).dur  = 0
               Roll.trk(UBIOFF,i1).vol  = 0
               Roll.trk(UBIOFF,i1).pan  = 0
               Roll.trk(UBIOFF,i1).pb   = 0
               Roll.trk(UBIOFF,i1).inst = 0
               Roll.trk(UBIOFF,i1).onoff = 0
               If  i1=vertical Then
                    Roll.trk(UBIOFF,i1).nota = 181
                    Roll.trk(UBIOFF,i1).dur  = 182
                    Roll.trk(UBIOFF,i1).vol  = 0
                    Roll.trk(UBIOFF,i1).pan  = 0
                    Roll.trk(UBIOFF,i1).pb   = 0
                    Roll.trk(UBIOFF,i1).inst = 0
                    Roll.trk(UBIOFF,i1).onoff = 0
               End If
          Next i1
          
          pmTk(0).MaxPos=MaxPos +6
          Print #1,"--> TERMINO copia o mover mas halla de fin secuencia ", posinueva
          ' el 182 original se bora al principio!
          ' aca el maxpos deberia achicarse....
          '''''''ya lo sume todo al inicio  MaxPos=finalnuevo +1
          ' *************************************************************************
          '///////////// COPIAR O MOVER POR DEBAJO DE FIN DE SECUENCIA O MAXPOS ////
          ' ************************************************************************
     Else 'MOVER ANTES DE MAXPOS TODAVIA NO IMPLEMENTADO PARA TICKS
          
     End If
     '-------------------------------------------------------------
     'Print #1, "---->>> hastat desdet "; hastat,desdet
     'voy a marcar sumandolde 2 a cada on off luego los muevo restandole 1
     ' BARRO DESDE EL FINAL AL COMIENZO DE LA ZONA
     ResetVariables=TRUE
End Sub
'------------------------

Sub correcciondeNotas(Roll As inst)
     
     Dim As Integer jpt=1, i1=1, comienzo , final,i2
     ' NA ES EL MAYOR VALOR NUMERICO,
     ' NB EL MENOR VALOR NUMERICO
     ' cant=(-1) si pulso flecha UP
     Dim As Integer desdet, hastat
     If pasoZona1 > 0 Then
          desdet = pasoZona1
     Else
          desdet=1
     End If
     If pasoZona2 > 0 Then
          hastat = pasoZona2
     Else
          hastat= MaxPos - 1
     End If
     'print #1,"CORRECION DE NOTAS ***********"
     For jpt = desdet To hastat
          For i1= NB To NA -13 ' 26-01-2022
               ' los semitoneos van de 0 a 11, las notas de 1 a 12, el 13 es el q esta fuera o cae fuera
               If ( (Roll.trk(jpt,i1).nota >= 0) And (Roll.trk(jpt,i1).nota <= 13 ) )  Then ' es semitono
                    'print #1,"Roll.trk(i1,jpt).nota ",Roll.trk(i1,jpt).nota
                    'print #1, "i1",i1
                    i2= i1 - restar (i1) 'Notapiano en funcion del indice del vector nR=i1
                    ' print #1, "i2",i2 ''Notapiano
                    ' print #1,"relnRNe (i2) ",relnRNe (i2)
                    ' print #1,"---------------"
                    If  Roll.trk(jpt,i1).nota <> relnRnE (i2) Then
                         Roll.trk(jpt,i1).nota = relnRnE (i2)
                    End If
               End If
          Next i1
     Next jpt
     
     ' Notapiano=nR - restar(nR) no sirve de mucho
     ' como llego de mousey a nR?
     'BordeSupRoll = BordeSupRoll -  inc_Penta
     'inc_Penta = Int((ALTO - BordeSupRoll) /(40))
     'Penta_y = BordeSupRoll + 14 * ( inc_Penta ) *( nro -1) ES GLOBAL
     'Penta_y + (notacur-1) * inc_Penta
     'lugar=Penta_y + (semitono +1) * inc_Penta  ''ES MOUSEY!!
     ' LUEGO SI TENGO MOUSEY
     ' nR=12 - notacur + (*po-1) * 13 'NOTACUR ES nsE
     ' con saber nsE y la po octava saco nR indice vector Roll !!
     ' nsE=semitono + 1 'semitono ahora va desde 0 a 11 usado por entrada de teclado y ahroa mouse
     '   nR=(11-semitono) + (*po -1 ) * 13
     ' osea semitono=nsE -1
     '    nR=(11- nse  +1) + (*po -1 ) * 13 = 12 - nsE + (*po-1)*13
     '   nR= 12 - nsE + (*po-1)*13
     '   nR=(12-nota) + (estoyEnOctava -1 ) * 13
     '   PianoNota= nR - restar (nR)
     ' nR=(12-nsE) + (estoyEnOctava -1 ) * 13 !!
     
     
End Sub
' 06-09-2021 jmg
'
'
Function RollCallback ( ByVal delta As Double, ByVal vec1 As UByte Ptr, ByVal leng As UInteger<64>, ByVal otro As Any Ptr ) As RtMidiCCallback
     'LOS PORTS Y CANALES ESTAN EN PMTK PORQUE USA ROLL
     ' LAS PARTES Y DATOS SE GRABAN EN TOCAPARAM(1) QUE SERAN CONVERTIDOS
     ' A ROLL EN EL NUEVO ALGORITMO...18-11-2024
     Dim As UByte Ptr memoria = vec1
     Dim As Integer partes
     dato1=*memoria: memoria += 1
     dato2=*memoria: memoria += 1
     dato3=*memoria   ' VELOCIDAD
     Print #1,"delta d1 d2 d3 ", delta; " ";dato1;" ";dato2;" ";dato3
     Dim As Double sumadelta=0
     
     
     '    If GrabarPenta=1 Then
     '       nRk=dato2
     '       PianoNota=CInt(nRk)
     '      ' Print #1,"mycallback nRk/pianonota ";nRk
     '
     '    EndIf
     
     '
     ' los datos midi llegan en tiempo real CON TIEMPO ENTRE EVENTOS DELTA
     ' Y A MEDIDA QUE LLEGAN SE REPRODUCEN TODAVIA NO ESTAN CARGADOS EN UNVECTOR
     ' ACA SE CARGA EN UN VECTOR (podra ser Roll)
     partes=delta/TickChico
     Select Case  dato1
     Case 144 ' on
          noteon dato2,dato3,pmTk(0).canalsalida, pmTk(0).portout, 1, 1
          
          
     Case 128 'off
          noteoff dato2,dato3,pmTk(0).canalsalida,pmTk(0).portout,1,1 'message(2)'
          
     End Select
     
     ' tick mas chico es 0.005208325 (ver [TickChico] en RTMIDIDEC)
     ' ergo divido timestamp por ese valor y obtengo la cantiad de divisiones
     ' que ocupara ese retardo timestamp/TickChico
     
     ' ENTRE EVENTOS
     jgrbRoll += 1
     If jgrbRoll=1 Then ' detiene la acumulacion de timestamp en PlayTocaAll
          arrancaPlay=SI
          Print #1,"arranco play o sea el usuario empezo a tocar la siguiente pista"
          
     End If
     
     '   CargaInRoll( jgrbRoll).modo=dato1 '144 o 128
     '   CargaInRoll( jgrbRoll).nota=dato2 ' Piano nota
     '   CargaInRoll( jgrbRoll).vel=dato3  ' velocidad
     
     If delta > 0  Then
          notamidi(jgrbRoll).partes=partes
          'CargaInRoll( jgrbRoll).partes=partes ' o cantidad de Ticks QUE HAY
          tocaparam(0).maxpos=tocaparam(0).maxpos+partes
     Else
          notamidi(jgrbRoll).partes=0
          ' CargaInRoll(jgrbRoll).partes=0
          tocaparam(0).maxpos=tocaparam(0).maxpos +1
     End If
     
     '---------------------------------------------------------
     Dim As Integer i1
     '''esto debe ser una estructura pasada por dato usuario de rollcallback
     DURK=delta
     If dato1=144 Then
          DURK144=delta ' es DURK
     End If
     If dato1=128 Then
          DURK128=delta
     End If
     
     '' Print DURK,dato1,dato2,dato3
     Select Case dato1
     Case 144 'on
          If DURK144 >= 0.005 Or DURK144 > 0 Then 'el 1er evento durk144=0  es valido
               cont144=cont144+1
               contid=contid+1
               notamidi(contid).dato1=dato1
               notamidi(contid).nota =dato2 'pianonota
               notamidi(contid).vel  =dato3 ' velocidad
               notamidi(contid).durk = DURK  ' para detectar acordes
               ' Print "cont144 ";cont144
               
               Select Case cont144
               Case 12
                    durafig(11)=DURK144
                    durafig(10)=durafig(10)+ DURK
                    durafig(9)= durafig(9) + DURK
                    durafig(8)= durafig(8) + DURK
                    durafig(7)= durafig(7) + DURK
                    durafig(6)= durafig(6) + DURK
                    durafig(5)= durafig(5) + DURK
                    durafig(4)= durafig(4) + DURK
                    durafig(3)= durafig(3) + DURK
                    durafig(2)= durafig(2) + DURK
                    durafig(1)= durafig(1) + DURK
                    
               Case 11
                    durafig(10)=DURK144
                    durafig(9)= durafig(9) + DURK
                    durafig(8)= durafig(8) + DURK
                    durafig(7)= durafig(7) + DURK
                    durafig(6)= durafig(6) + DURK
                    durafig(5)= durafig(5) + DURK
                    durafig(4)= durafig(4) + DURK
                    durafig(3)= durafig(3) + DURK
                    durafig(2)= durafig(2) + DURK
                    durafig(1)= durafig(1) + DURK
                    
               Case 10
                    durafig(9)= DURK144
                    durafig(8)= durafig(8) + DURK
                    durafig(7)= durafig(7) + DURK
                    durafig(6)= durafig(6) + DURK
                    durafig(5)= durafig(5) + DURK
                    durafig(4)= durafig(4) + DURK
                    durafig(3)= durafig(3) + DURK
                    durafig(2)= durafig(2) + DURK
                    durafig(1)= durafig(1) + DURK
                    
               Case 9
                    durafig(8)= DURK144
                    durafig(7)= durafig(7) + DURK
                    durafig(6)= durafig(6) + DURK
                    durafig(5)= durafig(5) + DURK
                    durafig(4)= durafig(4) + DURK
                    durafig(3)= durafig(3) + DURK
                    durafig(2)= durafig(2) + DURK
                    durafig(1)= durafig(1) + DURK
                    
               Case 8
                    durafig(7)= DURK144
                    durafig(6)= durafig(6) + DURK
                    durafig(5)= durafig(5) + DURK
                    durafig(4)= durafig(4) + DURK
                    durafig(3)= durafig(3) + DURK
                    durafig(2)= durafig(2) + DURK
                    durafig(1)= durafig(1) + DURK
                    
               Case 7
                    durafig(6)= DURK144
                    durafig(5)= durafig(5) + DURK
                    durafig(4)= durafig(4) + DURK
                    durafig(3)= durafig(3) + DURK
                    durafig(2)= durafig(2) + DURK
                    durafig(1)= durafig(1) + DURK
                    
               Case 6
                    durafig(5)= DURK144
                    durafig(4)= durafig(4) + DURK
                    durafig(3)= durafig(3) + DURK
                    durafig(2)= durafig(2) + DURK
                    durafig(1)= durafig(1) + DURK
                    
               Case 5
                    durafig(4)= DURK144
                    durafig(3)= durafig(3) + DURK
                    durafig(2)= durafig(2) + DURK
                    durafig(1)= durafig(1) + DURK
                    
               Case 4
                    durafig(3)= DURK144
                    durafig(2)= durafig(2) + DURK
                    durafig(1)= durafig(1) + DURK
                    
               Case 3
                    durafig(2)= DURK144
                    durafig(1)= durafig(1)+ DURK
               Case 2
                    durafig(1)= durafig(1)+ DURK
               Case 1
                    durafig(1)= DURK144
                    Print #1,"durafig(1) ",durafig(1)
               End Select
               DURK144old=DURK144
          End If
          'Print "durafig(1) "; durafig(1)
     Case 128 ' off
          If DURK128 >= 0.005   Then
               cont128=cont128+1
               contid =contid +1
               notamidi(contid).dato1=dato1
               notamidi(contid).nota =dato2 'pianonota
               notamidi(contid).vel  =dato3 ' velocidad
               notamidi(contid).durk = DURK ' para detectar acordes
               'Print "cont128 ";cont128
               Select Case cont128
               Case 1
                    durafig(1)=durafig(1)+DURK
                    durafig(2)=durafig(2)+DURK
                    durafig(3)=durafig(3)+DURK
                    durafig(4)=durafig(4)+DURK
               Case 2
                    durafig(2)=durafig(2)+DURK
                    durafig(3)=durafig(3)+DURK
                    durafig(4)=durafig(4)+DURK
               Case 3
                    durafig(3)=durafig(3)+DURK
                    durafig(4)=durafig(4)+DURK
               Case 4
                    durafig(4)=durafig(4)+DURK
                    
               End Select
               DURK128old=DURK128
               'Print "durafig(1) "; durafig(1)
          End If
     End Select
     
     If cont144=cont128 Then
          
          '      For i1= 1 To cont128
          '         Print "durafig nota ";nota(i1); " ";durafig(i1)
          '      Next i1
          If contid <> cont144 *  2 Then ' error
               huboerror=1
          Else
               huboerror=0  ' HABILITA EL PROCESAMIENTO
          End If
          cont144=0
          cont128=0
          If contid > 24 Then
               huboerror=2
               contid = 24
          End If
          'Else
          '   cantnotas=0
     End If
     
     
     
End Function
'-------------
Sub configurar_rango_pitchbend (semitonos As UByte, canal As UByte, portsal As UByte)
    Dim modo As UByte = 176 + canal ' 176 es el comando CC para canal 1
    Dim result As Integer
    Dim leng As UInteger = 3
    
    ' 1. Seleccionar RPN MSB (CC 101, Valor 0)
    message(1) = modo : message(2) = 101 : message(3) = 0
    result = send_message(midiout(portsal), pmsg, leng)
    
    ' 2. Seleccionar RPN LSB (CC 100, Valor 0)
    message(1) = modo : message(2) = 100 : message(3) = 0
    result = send_message(midiout(portsal), pmsg, leng)
    
    ' 3. Data Entry MSB -> Aquí fijamos los semitonos (CC 6, Valor 'semitonos')
    message(1) = modo : message(2) = 6 : message(3) = semitonos
    result = send_message(midiout(portsal), pmsg, leng)
    
    ' 4. Data Entry LSB -> Ajuste fino en 0 (CC 38, Valor 0)
    message(1) = modo : message(2) = 38 : message(3) = 0
    result = send_message(midiout(portsal), pmsg, leng)
End Sub

'---------------
Function mycallback ( ByVal deltatimeBACK As Double, ByVal vec As UByte Ptr, ByVal leng As UInteger<64>, ByVal otro As Any Ptr ) As RtMidiCCallback
''ESTA GRABACION SOPORTA HASTA 480 BPM DE PARA LA 3ERA PARTE DE UN TRESILLO DE SEMIFUSA!!
     ' en otro podre poner un ptr a Toca...
     ''Print #1,"entra a mycallback "
 ''' Dim As UByte canalext  
'' canalext=dato1 - 144   
'' canalext=dato1-128
'' usamos 5mseg  
'' esos 5mseg seria la mitad de la figura mas chica y a 240 bpm semi garrapatea  que no se usa por
'' ende podemos decir que esta grabacion soporta semifusa hasta 480 bpm
''-> 10 mseg son la mas chica a 60 bpm un tresillo de semi garrapatea , a 240 la mas chica seria 2.5 mseg
'' pero el tresillo semifusa a 60bpm es 0.041666 (reldur) 41 mseg, o sea a 240 bpm
'' el tresillo de semifusa sera 10 mseg, al doble 480 sera de 5 mseg,,
'' conclusion 5 mseg son la 3era parte de un tresillo de semifusa a 480 bpm!!  

     Dim As UByte Ptr memoria = vec
     dato1=*memoria: memoria += 1
     dato2=*memoria: memoria += 1
     dato3=*memoria  ''VELOCIDAD o bend ?
     dato1old=dato1
     If deltatime=0 Then 
        deltatimeBACK=0
        deltatime=99
     EndIf  
     DURk =deltatimeBACK
     
     Dim As Double sumadelta=0
     If GrabarPenta=1 Then
          nRk=dato2
          PianoNota=CInt(nRk)
          ' Print #1,"mycallback nRk/pianonota ";nRk
          
     End If
     
     Dim i As Integer
     Dim As Integer partes , traba=0
     
     
     /'
     For i =1 To leng
     Print " Byte "; i ; "=", *memoria ;
     memoria=memoria+1
     Next i
     If leng > 1 Then
     Print deltatime
     End If
     '/



     Select Case  dato1
     Case 144 To 159 ' on
          ' DIFERENCIA HABIA UN CHANGGEPROGRAM EN 148
     If HABILITAR_PITCHBEND=SI Then
        tbend1=Timer
        Print #1," haybend nota A, velocidad ";dato2,dato3 
        dato2old = dato2 ''nota1 A 
        dato3old = dato3 
     EndIf     
     canalext = IIf(dato1 > 144, dato1 - 144, tocaparam(ntoca).canal)
     Print #1," canalext "; canalext    
     If GrabarEjec=0  And HABILITAR_PITCHBEND=NO Then ' para tocar a volumen deseado VolEjec sin grabar
          dato3=CUByte(datoEjec)
          ''Print #1,"velocidad fija para tocar y oirse en este maldito teclado ",dato3
          ''Else
          ''  Print #1,"velocidad que llega dato3 ",dato3
     End If
         
     If startcall =0 Then startcall=1 EndIf
     If dato3=0 Then ' hay teclados que el off lo hacen con noteon  con VELOCIDAD O volumen=0 
        noteoff dato2,dato3,canalext,tocaparam(ntoca).portout,1,1 'message(2)'
        If dato1old = dato1 Then dato1old = 0 EndIf
     Else 
        ''DATOS PARA PITCHBEND ''dato2 ahora seria la segunda nota despues de en_curso es la nota 
         If dato2old <> 0 And dato2old <> dato2 And HABILITAR_PITCHBEND=EN_CURSO Then
            Print #1,"bend en curso dato2old A <> dato2 B ....";dato2old, dato2
            tbend2=Timer
            Dim As Integer semitonos = dato2- dato2old
            Print #1,"semitonos ";semitonos 
''Programar el RANGO UNIVERSAL (RPN) vía mensajes CC (176 + canal)
'' Enviamos CC 101=0, CC 100=0, CC 6=distancia absoluta
            Dim As UByte cmd_cc = 176 + canalext
            Dim As Double duracion_bend = tbend2 - tbend1 ''''0.05 + (127 - dato3) * 0.006
            deltatimeBack = duracion_bend
            configurar_rango_pitchbend (CUByte(Abs(semitonos)) ,canalext, tocaparam(ntoca).portout)
           ''noteon dato2old,dato3old,canalext, tocaparam(ntoca).portout, 1,1
' Evitamos que valores muy extremos arruinen la experiencia
Dim As Double vel_filtrada = 127-dato3old 

           Print #1,"vel_filtrada ";vel_filtrada
           Dim As UShort bend_fisico = (CShort(vel_filtrada) * 128) ' 16383/128,, dato3 es velocidad
           Dim As UShort sendbend
           ''If semitonos > 0 Then 
           ''   bend_fisico= bend_fisico +8192
           ''EndIf
           Print #1,"bend_fisico "; bend_fisico
           Print #1,"duracion_bend ";duracion_bend             
           Dim As Double t_inicio = Timer
           Dim As Double t_transcurrido = 0
           ''para grabarlo debo hallar una forma de grabar los parametros del bend
           ' nota comienzo es la anterior y final la siguiente
           ' los semitonos entre estas dos , el tiempo es la velocidad de la 1er nota
           ' o sea toda esta logica debe estar en el playTocaAll para tocar el pitchbend
           ' y tengo todos los datos nota A, B Velocidad de A ya grabados
           'cuando viene un 224 disparo una copia de esta logica y ejecuto el pitchbend
           If GrabarEjec =GrabarPistaEjecucion Then
              jgrb=jgrb+1                             
              CargaIn( jgrb).modo=224 '' notas de intervalo
              CargaIn( jgrb).nota=dato2old ''nota A
              CargaIn( jgrb).vel=dato2  '' Nota B
           EndIf 
           Do While t_transcurrido < duracion_bend ' solo para escuchar la ejecucion en vivo
                    t_transcurrido = Timer - t_inicio
                    ' Factor va de 0.0 a 1.0 a lo largo del tiempo definido
                    Dim As Double factor = t_transcurrido / duracion_bend
                                        
                    ' Si la distancia es positiva subimos (de 8192 a 16383)
                    ' Si es negativa bajamos (de 8192 a 0)
                    If semitonos > 0 Then
                        sendbend = 8192 + (bend_fisico * factor)
                    Else
                        sendbend = 8192 - (bend_fisico * factor)
                    End If
                    Print #1,"sendbend ";sendbend
                    If sendbend > 16833  Or sendbend >  65000 Then
                       Exit Do
                    EndIf    
                    ' Enviamos el bend usando la función de 14 bits corregida antes
                   pitchbend(sendbend, canalext, tocaparam(ntoca).portout)
'' aca grabamoca cada pitchbend en el archico otra forma economica seria solo grabar las notas que ya lo hice
'' y el tiempo o duracion del bend,,,cual elijo? creo reconstruir s eria mas econmico         
                   Sleep 5 ' Pequeña pausa para no saturar el procesador
            Loop
     '' noteon de la nota B segunda la dato2 actual la old era la nota A primera
          ''  Print #1,"enviamos nota B ";dato2   
            noteon dato2,dato3,canalext, tocaparam(ntoca).portout, 1,1
'volvemos al valor sin bend de reposo 8192
            pitchbend 8192, tocaparam(ntoca).canal, tocaparam(ntoca).portout
'---------grabamos parametros para reconstruir en el playback o para  despues grabar a disco
            If GrabarEjec =GrabarPistaEjecucion then   
               Dim lsb As UByte = sendbend Mod 128
               Dim msb As UByte = sendbend \ 128 ' División entera
             jgrb=jgrb+1
             CargaIn( jgrb).modo=224
             CargaIn( jgrb).nota=lsb
             CargaIn( jgrb).vel=msb
             partes=(deltatimeBack/TickChico)
             CargaIn( jgrb).partes=partes ' o nro Ticks ENTRE EVENTOS, convierto deltatime en tickschico
             tocaparam(ntoca).maxpos=tocaparam(ntoca).maxpos + partes
             pmEj(ntoca).MaxPos=tocaparam(ntoca).maxpos 

             jgrb=jgrb+1 ' reseteo al medio de la  rueda 8192 o 64 de la velocidad de la  tecla                             
             CargaIn( jgrb).modo=224
             CargaIn( jgrb).nota=dato2 ' nota B
             CargaIn( jgrb).vel=0 ' nota B indicara fin 224 dato
           EndIf
           HABILITAR_PITCHBEND=NO 
         Else
          '' primer nota A del pitchbend o nota normal sin bend
          '' Print #1,"enviamos nota A ";dato2	
           noteon dato2,dato3,canalext, tocaparam(ntoca).portout, 1,1
           If HABILITAR_PITCHBEND=SI Then
              HABILITAR_PITCHBEND=EN_CURSO
           EndIf
         EndIf
     EndIf  
'''    Print #1, "ON  "; dato1;" ";  dato2;" "; dato3
      ''         Print #1, "tocaparam(ntoca).canal ";tocaparam(ntoca).canal 
     Case 128 To 143 'off
          If dato1 > 128 Then
            canalext = dato1-128
           noteoff dato2,dato3,canalext,tocaparam(ntoca).portout,1,1 'message(2)'
          Else
            noteoff dato2,dato3,tocaparam(ntoca).canal,tocaparam(ntoca).portout,1,1 'message(2)'
          EndIf
          ' DIFERENCIA
   ''       Print #1,  "OFF  ";dato1;" ";  dato2;" "; dato3
       ' Print #1, "tocaparam(ntoca).canal ";tocaparam(ntoca).canal
     Case 224 To 239 ' pitchbend Pitch Wheel Change ejecucion con rueda real completar
         Print #1,"224 a 239 whell "; dato1
'' viene un pitchbend del teclado 
         Dim bendx As UShort=dato3*128+dato2 ' en este caso si viene de un teclado dato2 y dato3 arman el numero de 14 bits 
         If dato1 >224 Then
            canalext = dato1-224
           pitchbend bendx,canalext, tocaparam(ntoca).portout
         Else
          pitchbend bendx,tocaparam(ntoca).canal, tocaparam(ntoca).portout
         EndIf 
     End Select
     
     
     ' tick mas chico es 0,005208325 (ver [TickChico] en RTMIDIDEC)
     ' ergo divido deltatime por ese valor y obtengo la cantiad de divisiones
     ' que ocupara ese retardo deltatime/TickChico
     '''Print #1,"GrabarEjec =GrabarPistaEjecucion ",GrabarEjec, GrabarPistaEjecucion
     If GrabarEjec =GrabarPistaEjecucion  And dato1< 224 Then ''graba en la pista seleccioanda
          partes=(deltatimeBack/TickChico) ' o cantidad de Ticks ENTRE EVENTOS
          jgrb += 1 ''JGRB CUENTA EVENTOS ON OFF ETC 
          If jgrb=1 And nroCompasesPatron> 0  Then
               ' RECUPERO LOS TICKS QUE CONTENDRA EL PATRON, LO BLANQUEO PARA LUEGO
               ' CONTROLAR SU LLENADO
               nroTicksPatron =pmEj(ntoca).MaxPos 'hay patron
               pmEj(ntoca).MaxPos=0
               tocaparam(ntoca).maxpos=0
          End If
          CargaIn( jgrb).modo=dato1 '''creo deberia mover esto cuando partes > 0 
          CargaIn( jgrb).nota=dato2
          CargaIn( jgrb).vel =dato3
          
          If pmEj(ntoca).MaxPos >= nroTicksPatron And nroTicksPatron > 0   Then
               ' termino la grabacion del patron no se graba mas en CargaIn
               Print #1, "ENTRO POR PATRON"
               GrabarEjec =PatronDeEjecucionCompleto
          Else
               
               ' aca vamos a marcar los compases para controlar el numero de ellos las repeticiones
               ' las grabaciones encima o reemplazando datos y la creacion  de patrones,
'EL TIEMPO MAS CHICO PRACTICO SERIA SEMIFUSA EN UN TIEMPO MUY RAPIDO 400 BPM POR EJEMPLO 
' LA NEGRA DURA 60 SEG/400 = 0,15 SEG. SEMIFUSA = 0,15 /16=0,009375 9 mseg o sea 5 mseg seria mas del doble
'' en bpm 750
               If deltatimeBACK > 0.005  Then '   5mseg  equivaldria a semifusa a 750 bpm
                    CargaIn( jgrb).partes=partes ' o nro Ticks ENTRE EVENTOS, convierto deltatime en tickschico
                    tocaparam(ntoca).maxpos=tocaparam(ntoca).maxpos + partes
                    pmEj(ntoca).MaxPos=tocaparam(ntoca).maxpos
                     
               Else
                    Print #1,"PARTES < 0.005 " ' ENTRA UNA SOLA VEZ, NO CONSIDERA DURACIONES MENOTES A 5 MSEG
                    CargaIn(jgrb).partes=0
                   tocaparam(ntoca).maxpos=tocaparam(ntoca).maxpos + 1
                   pmEj(ntoca).MaxPos=tocaparam(ntoca).maxpos                    
               End If
          End If
          ''  Else
          ''      Print #1,"no se graba nada ............."
     End If
  Return 0
End Function
'---------------
Function extcallback ( ByVal deltatimeBACK As Double, ByVal vec As UByte Ptr, ByVal leng As UInteger<64>, ByVal otro As Any Ptr ) As RtMidiCCallback
'''///////////MULTIPISTA EL CANAL SEPARA PISTAS
''**************************************************************
' muy poca diferencia pero separamos porque se podria tocar en otra pista mientras se graba multipista
'' EL CANAL YA ESTA EN  DATO1 !!!
''grbar midi-in en varios canales
'' verificar que mycallback no este abierto siloesta cerrarlo
'' verificar que rollcallback no este abierto si lo esta cerrarlo
'' YA LO HACE CTRL1216 AL PRINCIPIO
'''FF 20 01 cc MIDI Channel Prefix  CON EL CANAL REPARTIRE LOS DATOS
'' UBYTE VA DE 0 A 255  O SEA 0 A FF. EL FF ENTRA EN EL DATO1
'' EL 20 ENTRA EN DATO2, Y EL 1 EN DATO3,, 
'' e lcanadl esta en dato1 
tiempoAbsolutoTotal += deltaTimeBACK
Dim As Double  deltaTimeRealDelCanal=0
     Dim As UByte Ptr memoria = vec
     dato1=*memoria: memoria += 1
     dato2=*memoria: memoria += 1
     dato3=*memoria:  ''VELOCIDAD

     If deltatime=0 Then 
        deltatimeBACK=0
        deltatime=99
     EndIf  
     
     Dim As Double sumadelta=0
     
     Dim i As Integer
     Dim As Integer partes , traba=0
     Dim As UByte canalext 
     ' podemos agregar mas codigos como pitchbend Ennn o 14nnn
     ' AGREGAMOS EL CANAL QUE  HARA DE FILTRO
     Select Case  dato1
     Case 144 To 159 ' on 1001 0000 ---hex 90 + canal
          ' DIFERENCIA HABIA UN CHANGGEPROGRAM EN 148
          canalext=dato1 - 144 ' el 0 es canal=1
     deltaTimeRealDelCanal = tiempoAbsolutoTotal - ultimoTiempoRegistradoPorCanal(canalext)
     ultimoTiempoRegistradoPorCanal(canalext) = tiempoAbsolutoTotal
          ntoca=canalext     
       If startcall =0 Then startcall=1 EndIf
               
       '''  noteon dato2,dato3,canalext, tocaparam(ntoca).portout, 1,1
          
               Print #1, "ON  "; dato1;" ";  dato2;" "; dato3
          
     Case 128 To 143 'off 1000 0000 --- hex 80
         canalext=dato1-128
         ntoca=canalext   
       '''   noteoff dato2,dato3,canalext,tocaparam(ntoca).portout,1,1 'message(2)'
          ' DIFERENCIA
               Print #1,  "OFF  ";dato1;" ";  dato2;" "; dato3
     Case 224 ' pitch bend
     Case 192 ' program change 
          

     End Select
     
     ''con canalext elijo en que track o pista coloco los datos asi
     '' clasifico los datos por canal...
     ' tick mas chico es 0,005208325 (ver [TickChico] en RTMIDIDEC)
     ' ergo divido deltatime por ese valor y obtengo la cantiad de divisiones
     ' que ocupara ese retardo deltatime/TickChico
     '''Print #1,"GrabarEjec =GrabarPistaEjecucion ",GrabarEjec, GrabarPistaEjecucion
     If GrabarMidiExterno=GrabarMidiMultipista  Then ''graba en la pista seleccioanda
          partes=(deltaTimeRealDelCanal/TickChico) ' o cantidad de Ticks ENTRE EVENTOS
          Mjgrb += 1 ''JGRB CUENTA EVENTOS ON OFF ETC 
         'If CargaIn( jgrb).modo > 0 Then ''ESTAMOS GRABANDO ENCIMA PaRA NO PISAR Y HACER EFECTO DE ACORDE SUMAMOS 1
      '   jgrb=jgrb+1 ' 19-07-2026
      'EndIf
''el drama es que el deltatimeBack es para todos los canales ahora!
          MultiCargaIn( Mjgrb,canalext).modo=dato1 '' aca va la info de canal tambien!!
          MultiCargaIn( Mjgrb,canalext).nota=dato2
          MultiCargaIn( Mjgrb,canalext).vel=dato3
'''   no debo tocar nada del codigo dato1 ya tiene el canal!!!
               
               ' aca vamos a marcar los compases para controlar el numero de ellos las repeticiones
               ' las grabaciones encima o reemplazando datos y la creacion  de patrones,
' aca se graba todo por mas chico que sea el deltatime porque siendo vario canales puede haber mucho
' acorde entre canales 
          If deltatimeBACK > 0.005  Then '   5mseg  
             MultiCargaIn( Mjgrb,canalext).partes=partes ' o nro Ticks ENTRE EVENTOS, convierto deltatime en tickschico
             tocaparam(canalext).maxpos=tocaparam(canalext).maxpos + partes
             pmEj(canalext).MaxPos=tocaparam(canalext).maxpos
                     
          Else
       ''      Print #1,"PARTES < 0.005 " ' ENTRA UNA SOLA VEZ, NO CONSIDERA DURACIONES MENOTES A 5 MSEG
             MultiCargaIn(Mjgrb,canalext).partes=0
             tocaparam(ntoca).maxpos=tocaparam(ntoca).maxpos + 1
             pmEj(ntoca).MaxPos=tocaparam(ntoca).maxpos                    
          End If
     End If

   Return 0
End function
'--------------------------------------
Sub GrabarMidiIn ( ByRef  par As  paramGrabamidi,i1 As Integer) ' I1 PISTA
     '' ya Graba en version 2
     ''' i1 nro de pista pis
     '' deberemos leer en verison 1 y dos distinguiendo  con fecha=now
     On Local Error GoTo fail
     ' tengo que grabar el tempo
     ' tocap As vivo, ntkp As Integer,tocaparam  As ejecparam  Ptr)
     Dim As Long j, driver=0
     Dim As String  nombreg,nombreconpath
     ' y ntkp de donde vien quien lo ajusta? ntkp debe venir informado!!!
     pathdir=GetPathPart( DirEjecSinBarra)

    If pathdir = "" Then
      pathdir=ROLLDIR
     EndIf

     Print #1,"pathdir GRABARMIDIIN",pathdir  'OK
     nombreg =pgmidi.tocap.nombre  ' 23-04-2024 OK  SIN .EJEC
     par.tocap=tocaparam(i1)
     par.tocap2=tocaparam2(i1)
     Print #1,"///=> GrabarMidiIn NombreCancion, nombre sin path, PISTA ",NombreCancion, nombreg,   i1
     Dim kp1 As Integer
     kp1=InStr(nombreg,".ejec")
     If kp1=0 Then
          nombreg=nombreg+".ejec"  'OK
     End If
     
     driver=InStr(pathdir,":\")   
     Dim  As Integer barra1, barra2
     If  NombreCancion > "" And driver>0 Then
          barra1=InStrRev(NombreCancion,"\")
          barra2=InStr(nombreg,"\")
          Print #1, "barra1 barra2 ", barra1, barra2
          'aca podriamos copiar el original en temp antes de pisarlo
          nombreconpath=NombreCancion+nombreg
          If Len(NombreCancion)=barra1  Then
               CreateDir(NombreCancion+"Temp") ' ok
          End If
          If Len(NombreCancion)>barra1 And barra2=1 Then
               CreateDir(NombreCancion+"\Temp") ' ok
          End If
          copiarATemp ( nombreconpath, nombreg)
          Print #1," va a grabar con path ",nombreconpath
     Else
         nombreconpath=ROLLDIR+nombreg
     End If
     
     Print #1,"nombre de archivo  grabando de ejec",nombreg
     ' carga de parametros:
     Print #1, "GrabarMidiIn pmEj(ntkp).MaxPos ";pmEj(ntkp).MaxPos
     Print #1, "GrabarMidiIn pgmidi.tocap.maxpos "; pgmidi.tocap.maxpos
     
     
     '''  par.tocap.delta   =tocaparam(ntoca).delta no estaba hace fañta o no
     ' delta sol ose usa en unif que no separa que esta en playtocaAll
     
     nombreg=Trim(nombreg)
     par.tocap.nombre  =nombreg
     '      Print #1,"GrabarMidiIn titulos   ", nombreg
     '      Print #1,"GrabarMidiIn MAXPOS ",    par.tocap.maxpos
     '      Print #1,"GrabarMidiIn delta "     ,par.tocap.delta
     '      Print #1,"GrabarMidiIn nombre " ,   par.tocap.nombre
     '      Print #1,"GrabarMidiIn portout " ,  par.tocap.portout
     '      Print #1,"GrabarMidiIn portin "   , par.tocap.portin
     '      Print #1,"GrabarMidiIn patch "     ,par.tocap.patch
     '      Print #1,"GrabarMidiIn canal "     ,par.tocap.canal
     '      Print #1,"GrabarMidiIn orden "     ,par.tocap.orden
     maxgrb=par.tocap.maxpos '27-11-2024
     Print #1,"GrabarMidiIn maxgrb" ;maxgrb
     
     ngm=15
     Print #1,"GrabaMidiin freefile ngm ",ngm
     
     If   Open( nombreconpath  For Binary Access Write As #ngm)  <> 0 Then
          Print #1,"Imposible Grabar midi in" + nombreconpath
     Else
          tocaparamCabeza(i1).fecha=Now
          tocaparamCabeza(i1).autor=""
          tocaparamCabeza(i1).version=2
          ' todods los otros  campos de tocaparam se llenaron antes
          tocaparam(i1).nombre=nombreg
          
          
          
          tocaparam2(i1).sonido        =pmEj(i1).sonido
          tocaparam2(i1).pan           =pmEj(i1).pan
          tocaparam2(i1).Eco           =pmEj(i1).Eco
          tocaparam2(i1).coro          =pmEj(i1).coro
          Print #1,"QUE CORO DE MIERDA GRABO ? ", tocaparam2(i1).coro
          tocaparam2(i1).vibrato       =pmEj(i1).vibrato ''' nu
          tocaparam2(i1).ejec          =pmEj(i1).ejec
          tocaparam2(i1).canalx        =pmEj(i1).canalx
          tocaparam2(i1).canalsalida   =pmEj(i1).canalsalida
          tocaparam2(i1).vol           =pmEj(i1).vol
          tocaparam2(i1).TipoCompas    =pmEj(i1).TipoCompas
          tocaparam2(i1).tipoDelta  = 1 ' a partir de esta veriosn de roll grabara nro ticks en vez de tiempo
          If tiempoPatronEjec = 0  And pmEj(i1).tiempoPatron=0 Then
               tiempoPatronEjec = 60
               pmEj(i1).tiempoPatron=60
          End If
          If tiempoPatronEjec > 0  And pmEj(i1).tiempoPatron >0 Then
               If tiempoPatronEjec <> pmEj(i1).tiempoPatron Then
                    pmEj(i1).tiempoPatron= tiempoPatronEjec
               End If
          End If
          'verificar como se cambi tiempo patron en ejec
          Dim mit As aUshort
          mit.ST =pmEj(i1).tiempoPatron
          tocaparam2(i1).tiempoPatron1 = mit.tp1
          tocaparam2(i1).tiempoPatron2 = mit.tp2
          tocaparam2(i1).pitchbend     = pmEj(i1).pitchbend
          
          Dim tocaparamaux0 As ejeccabeza
          tocaparamaux0=tocaparamCabeza(i1)
          
          Dim tocaparamaux1 As ejecparam
          tocaparamaux1=tocaparam(i1)
          tocaparamaux1.nombre=nombreg
          
          Dim tocaparamaux2 As ejecparam2
          tocaparamaux2=tocaparam2(i1)
          
          
          FileFlush (ngm)
          
          Put #ngm,, tocaparamaux0 '1ero encabezado
          Put #ngm,, tocaparamaux1      '2do parametros version 1
          Put #ngm,, tocaparamaux2     '3ero parametros adicionales version2
          Put #ngm,, Toca(i1).trk()   '2do datos
          FileFlush(ngm)
     End If
     Print #1,"grabado ARCHIVO, ¿GRABO Toca(i1).trk() ??? ", nombreconpath
     Sleep 100
     Close 15
     FileFlush (ngm)
     'tocatope no lo estoy usando deberia ser el nro de pistas maximo
     Exit Sub
     
     fail:
     Dim errmsg As String
     If  Err > 0 Then
          errmsg = "FAIL Error GrabarMidiIn" & Err & _
          " in function " & *Erfn & _
          " on line " & Erl & " " & ProgError(Err)
          Print #1, errmsg
     End If
     
     
End Sub



Sub crearsecuencia(Track() As sec, posn As Integer, ntk As Integer)
     ' ON LISTOS, FALTA LOS OFFS
     'Track(ntk).trk(posn,1) 1 a 12 va la segunda..
     ' la melodia se carga todo en (posn,1) el acorde en (posn,x) x=2 a 12
     ' recibe una instancia de Track no todo el vector
     ' cuadno se carga el acorde se hara un sort del mismo incluido la
     ' nota existente en posicion 1 y se ordenara de menor a mayor de modo que
     ' siemrpe resultara facil dar ON a todas al mismo tiempo y luego dar off
     ' de menro a mayor, 1er paso para mantener el play de acordes con notas de
     ' distinto tamaño.
     ' si el usu ingresa acorde en campo OK se pone 1, sino sera una nota ordinaria
     ' con 0 (eso se hará en sub cursor...) <HACER>
     ' acorde irá de 1 a 12 , 1 no hay acorde 12 lo maximo
     ' si cargo un roll debo calcualr la Notapiano
     Dim As Integer I,J,cnt
     Dim vecs(1 To 12) As poli
     'Print #fs,"ntk --------------------------",ntk,posn
     '
     
     For i=1 To 12
          'Print #fs, i, Track(ntk).trk(posn,i).nota, Track(ntk).trk(posn,i).dur
          vecs(i).dur = CInt  (Track(ntk).trk(posn,i).dur )
          vecs(i).nota = Track(ntk).trk(posn,i).nota
          vecs(i).vol = Track(ntk).trk(posn,i).vol
          vecs(i).pan = Track(ntk).trk(posn,i).pan
          vecs(i).pb = Track(ntk).trk(posn,i).pb
          
     Next i
     ' volumenm cero si dur esta entre 46 a 90 o de 136 a 180
     
     'Print #fs,"--------------------------"
     
     If Track(ntk).trk(posn,1).acorde > 1 Then
          cnt= Track(ntk).trk(posn,1).acorde
          '     Print #fs,"acorde ",cnt
          qsort( @vecs(1).dur, cnt, SizeOf(poli), @QCompare )
          '      Print #fs,"despues de sort muestra"
          For i=1 To cnt
               '        Print #fs, vecs(i).nota,vecs(i).dur
          Next i
          '      Print #fs,"fin muestra sort "
     End If
     For i=1 To 12
          Track(ntk).trk(posn,i).dur  = CUByte(vecs(i).dur)
          Track(ntk).trk(posn,i).nota = vecs(i).nota
          Track(ntk).trk(posn,i).vol  = vecs(i).vol
          Track(ntk).trk(posn,i).pan  = vecs(i).pan
          Track(ntk).trk(posn,i).pb   = vecs(i).pb
          
          
     Next i
     ' el maximo valor  de estos ticks es 128 la q sigue de semifusa garrapatea
     ' y eo maximo de duracion es 1,75 * 128 segun pesoDur=224 ticks
     ' ergo a tick lo puedo representar por un UBYTE como siempre
     ' SUPONGO ACORDE DE DISTINTAS DURACIONES
     For  I= 1 To 12 'PTrack.trk(posn,I).acorde
          If Track(ntk).trk(posn,I).nota > 0 And  Track(ntk).trk(posn,I).dur >= 1 And _
               Track(ntk).trk(posn,I).dur <= 180 Then
               If posn = 1 Then
                    Track(ntk).trk(posn,I).tick=0
               Else
                    Track(ntk).trk(posn,I).tick=(pesoDur(Track(ntk).trk(posn,I).dur)/d7)*128 + _
                    Track(ntk).trk(posn-1,1).tick
               End If
               ' guardar si es > 0 ON, notapiano,vol,pan,pb,inst y guargar tick=0
               Print #5,posn;",";"ON,";Track(ntk).trk(posn,I).nota;",";Track(ntk).trk(posn,I).vol; ","; _
               Track(ntk).trk(posn,I).nnn;",";Track(ntk).trk(posn,I).tick;","; _
               (Pesodur(Track(ntk).trk(posn,I).dur)/d7)*128;",";Track(ntk).trk(posn,I).dur
               
               
          End If
     Next I
     
End Sub
'-------
Function convA5cifras( velMetronomoIzq As integer) As String
     ' 100 es 32757,  x*32767/100
     Dim As Integer ajuste , n1
     Dim As String cifras
     ajuste = (velMetronomoIzq * 32767)/100
     cifras=Str(ajuste)
     n1=Len (cifras)
     Do While n1< 5
          If n1< 5 Then
               cifras="0"+cifras
               n1=Len (cifras)
          End If
     Loop
     convA5cifras=cifras
     ''Print #1,"cifras ",cifras
     
End Function
'---------------
Sub soundcall
     ' INTENTAMOS USAR SOLO RIMSHOT PARA TODO MIDI WAV MP3 CANCION ROLL TRACK
     
     ''PlaySound(".\recur\RIMSHOT.wav", 0, SND_FILENAME+SND_NODEFAULT +SND_ASYNC)
     ' si reprodusco un mp3 viedo o way en elrreproductor de media
     ' el metronomo deja de oirse porque da error abre el mismo port y se congela
     ' usamos midi para el metronomo y listo se fini
     ' con otro playmovie pasa lo mismo
     ''Print #1,"MOV_FLAG ";MOV_FLAG
     If MOV_FLAG=1 Then
          SetFocus (hwndMEDIA)
          SetForegroundWindow(hwndMEDIA)
     End If
     If MOV_FLAG=1 Or MOV_FLAG=0 Or CPlay=SI Or Playb=SI Or MOV_FLAG=4 Then ' no hay mas retrasos 27-04-2026
     If MOV_FLAG=4 THEN  
         If volalto=3 Then
               'velMetronomoIzq=100:velMetronomoDer=100
               volhder =  65535
               volhizq =  65535
       EndIf
       If volalto=2 Then ' semi fuerte
               ''velMetronomoIzq=10:velMetronomoDer=10
               volhizq =  49150
               volhder =  49150
       End If
       If volalto=1 Then ' normal
               ''velMetronomoIzq=10:velMetronomoDer=10
               volhizq =  32767
               volhder =  32767
       End If
       If volalto=0 Then ' silencio
               ''velMetronomoIzq=10:velMetronomoDer=10
               volhizq =  0
               volhder =  0
       End If


     ENDIF
          volumenTotal = (CULng(volhder) Shl 16) Or volhizq
      ''Print #1,"retrasoMetronomo ";retrasoMetronomo
          Sleep retrasoMetronomo ''DEPENDE DE LA PC???
          waveoutSetVolume(0,volumenTotal)
      ''Print #1,"LLAMA A PLAYSOUND "
      
      If audiometronomo=0 Or cadenapulsos > "" Then  
             PlaySound(ROLLDIR+"recur\RimShot.wav", 0, SND_FILENAME+SND_NODEFAULT +SND_ASYNC)
      Else
        If Instancia=ARG0_EN_LINEA Then ''ventana control
            If  terminar_metronomo=1 Then 
              WindowStartDraw(hwndC,410,770,25,25,1) 
              ImageDraw(Load_image(ROLLDIR+"recur\fondometronomo.bmp"),0,0)
              StopDraw
           Else          
              If llave=0 Then  ''switch flip flop
               WindowStartDraw(hwndC,410,770,25,25,1) 
               ImageDraw(Load_image(ROLLDIR+"recur\AMARILLO.bmp"),0,0)
               StopDraw
               llave=1
              Else  
               WindowStartDraw(hwndC,410,770,25,25,1) 
               ImageDraw(Load_image(ROLLDIR+"recur\TURQUESA.bmp"),0,0)
               StopDraw
               llave=0
             EndIf 
           EndIf 
        EndIf 
      EndIf
     End If
     
End Sub
Sub metronomo ()
     Dim  As Integer pista , k
     ' no hay ningun acento solo taps de igual sonido
     ' si usamos PlaySound o Playmovie la  cosa anda igual al reproducir un mp3 o wav
     ' el metronomo deja de andar .....cuac
     ''Dim As Integer Movie
     '''Sleep retrasoMetronomo ' 330 en mi PC se sincronizan metronomo  e inicio de la primer nota
     ' pero en otras compus??? probare en otra y sino debere poner un ajuste
     ' para que el usuario ajuste este valor
     'Print #1,"========ENTRO A METRONOMO """
     CantTicks=CantMin * PPQN * tiempoPatron
     If (CANCIONCARGADA=FALSE And ROLLCARGADO=FALSE  And  terminar_metronomo=0 ) Then '' And GrabarEjec=DesHabilitaGrabar  Then
          Print #1,"ENTRA POR ACA SIN NINGUN PLAY,cadenapulsos ";cadenapulsos
           Print #1,"terminar_metronomo  ";terminar_metronomo
      Print #1," GrabarEjec ";GrabarEjec
      medio_metronomo_on=TRUE
          cadenapulsos=Trim(cadenapulsos)
          Dim As Integer lenc =Len(cadenapulsos), guardlen=lenc,cnt=0
          Dim car As String * 1
           MOV_FLAG=0
          Do ' metronomo libre comun incluye los ejec
               If  CPCS=0 And CPSS=0 And cadenapulsos="" Then
           ' Print #1, "LLAMA A SOUNDCALL"
            medio_metronomo_on=FALSE
            threadsound = threadCall soundcall
            SetThreadPriority(threadsound , -2 ) 'VV
            
               Else
           tic=1
                    If CPCS >0 Then  'cantidad de pulsos con sonido
                         threadsound = threadCall soundcall
               SetThreadPriority(threadsound , -1 ) 'VV
                         CPCS=CPCS-1
                    End If
                    If CPSS > 0 And CPCS=0 Then
                         CPSS=CPSS-1  'cantidad de pulsos sin sonido
                    End If
                    If CPCS=0 And CPSS=0 Then
                         CPCS=GUARDOCPCS
                         CPSS=GUARDOCPSS
                    End If
               End If
               If lenc > 0 Then
            MOV_FLAG=4 
                    cnt=cnt+1
                    car= Mid(cadenapulsos,cnt,1)
                    If car="1" Then
                         volalto=1 'volumen nornal
                         threadsound = threadCall soundcall
               SetThreadPriority(threadsound , -2 ) 'VV
                    End If
                    If car="2"  Then ' volumen semi fuerte
                         volalto=2
                         threadsound = threadCall soundcall
               SetThreadPriority(threadsound , -2 ) 'VV
                    End If
                    If car="3"  Then ' volumen  fuerte
                         volalto=3
                         threadsound = threadCall soundcall
               SetThreadPriority(threadsound , -2 ) 'VV
                    End If

                    If car="0" Then
                         volalto=0
                    End If
                    If car=":" Then
                         volalto=0
                    End If
           
               End If
               
               If car<> ":" Then
            duracion(Timer, (60/(tiempoPatron)) / FactortiempoPatron) 'jmgtiempo
                  PlaySound(NULL, NULL, 0)
         EndIf    
               If cnt=lenc And LENC> 0 Then
                   cnt=0
             If car= ":" Then
             Else
                Exit Do
             EndIf
               End If

               If terminar_metronomo=1 Then
                    tic=0
                    cnt=0
                    Exit Do
               End If
               
          Loop
     Else
          Dim MAXM As Integer
          If CANCIONCARGADA=TRUE Then
               MAXM=MaxPosTope
          Else
             If ROLLCARGADO=TRUE Then
                  MAXM=pmTk(0).MaxPos
             Else
            MAXM=CantTicks  ''' para grabacion ejec
         Print #1,"MAXM=CantTicks " ;MAXM
         EndIf
      EndIf 
          Print #1,"ENTRA POR ACA EN PLAY ROLL MaxPos  GrabarEjec ",MAXM,GrabarEjec '' no es cancion
          terminar_metronomo=0
          'Print #1,"ROLLDIR+ recur\RimShot.wav" , ROLLDIR+"recur\RimShot.wav"
          Dim jmetro As Integer
          terminar_metronomo=0
         If GrabarEjec=GrabarPistaEjecucion   Then  '' PARA GRABAR EJECUCION MIDI-IN
Print #1,"DEBE TOCAR EL METRONOMO DURANTE GRABACION DE EJEC ",MAXM
          
          Do
            PlaySound(".\recur\RIMSHOT.wav", 0, SND_FILENAME+SND_NODEFAULT +SND_ASYNC)
              duracion(Timer, (60/tiempoPatron) / FactortiempoPatron) 'jmgtiempo
             If GrabarEjec=HabilitaGrabar   Then ' SE PULSO BTN_MIDI_PARAR ..TERMINAR METRONOMO=1 SE EJECUTA ANTES NO SE DONDE
                Exit Do
             EndIf
          Loop  
 PlaySound(NULL, NULL, 0)
 threadDetach (threadmetronomo)


         Else
Print #1,"ELSE-------------- "
               For jmetro=1 To MAXM
                    If jmetro=jply Or  MEDIO_METRONOMO_ON=TRUE  Then ' PARA PLAY CON METRONOMO DE GRAFICO
''Print #1,"DEBE TOCAR EÑ METRONOMO DURANTE PLAY GRAFICO  O REPRODUCTOR MEDIOS ",MAXM
                       threadsound = threadCall soundcall
                       SetThreadPriority(threadsound , -1 ) 'VV
                        duracion(Timer, (60/(tiempoPatron)) / FactortiempoPatron) 'jmgtiempo
                        If terminar_metronomo=1  Then
                            terminar_metronomo=0
                            tic=0
                            Exit For
                        End If
                   End If
               Next jmetro
         EndIf
      EndIf
     PlaySound(NULL, NULL, 0)
     ''--------------otro metodo con windows player ???
     ''Add a reference to C:\Windows\System32\wmp.dll
     'player1.URL = *pp
     
     'var player2 = new WMPLib.WindowsMediaPlayer();
     'player2.URL = @"C:\audio_output\sample2.wav";
     '----otro mas winmm
     
End Sub
'--------------------
Sub abrirPortoutEjec(j As Integer)

     '------------hace falta abrir la salida
     Print #1,"abrirPortoutEjec abriendo port.... "
     Print #1,"abrirPortoutEjec midiout ",j, *nombreOut(j)
     If InStr(*nombreOut(j),"Microsoft")>0 And  PORT_MICROSOFT=0 Then
          Print #1,"No se usa Microsoft"
     Else
          If listoutAbierto( j) = 0 Then
               If listoutCreado( j)=0 Then
                    midiout(j) = rtmidi_out_create_default ( )
                    listoutCreado( j)=1
               End If
               open_port midiout(j),j, nombreOut(j)
               Dim As Integer    porterror=Err
               listoutAbierto( j) = 1
               Print #1,"abro ",*nombreOut(j)
               porterrorsub(porterror)
          Else
               Print #1,"PORT OUT YA ABIERTO ",listoutAbierto( j),*nombreout(j)
          End If
     End If
     
     ''Print #1,"Port usando en Play Ejec teclado ",portout
     ''Print #1,"-------------------------------------"
     
End Sub
'------------------
Sub PlayTocaAll(nt As Integer Ptr )
     On Local Error GoTo fail
valorpan=64
For ntk=0 To 32
      pmTk(ntk).pan=CUByte(valorpan)
Next ntk
      pmTk(0).pan=CUByte(valorpan)
For ntkp=1 To 32
      pmEj(ntkp).pan=CUByte(valorpan) 
      tocaparam2(ntkp).pan=CUByte(valorpan)
Next ntkp
ntk=0
ntkp=1

     ' las pistas fueron cargadas en un vector redim de 384000 no uso el maxgrb habria que
     ' usarlo y ponerlo como se debe,,,usar un redim de maxgrb el probel aes que maxgrb se pisaba
     ' en cargarmidiin ahora se arreglo veo si anda ,,,probar
     '////////////////////////////TOCAALL/////////////////////////
     '//// HARIAN FALTA REPETICIONES EN EJECUCIONES ? PODRIA SER , SE SUMA A LAS DE PISTAS DE
     '//// RTK CANCION? creo q las repeticiones quedaran en el grafico nada mas...despues de todo
     '//// el usuario puede pasar una ejecucion a pista rtk y ahi ponerle la repeticion,,
     '//// se podria implementar una repeticion.
     '//// las repeticiones son a nivel de cancion para todas las pistas y las ejecuciones
     '//// PODRIA HACER REPETICIONES PARA UNA SOLA PISTA EN UNA CANCION???? PODRIA SER BUENO
     '//// PARA UNA BATERIA PARA ELLO PODRIA EJECUTAR UN PLAYALL CON REPETICIONES ADEMAS DE
     '//// PLAYcANCION Y PLAYTOCAALL, ESTAS SERIA CANCIONES CADA UNA Y LA PLAYALL UNA PISTA
     '//// AISLADA....PODRIAMOS MARCAR EN LA CANCION QUE UNA PISTA NO SE TOCA CON PLAYCANCION
     '//// SINO AISLADAMENTE CON PLAYALL!!!
     ' perfeccionar los eventos deven seguir un patron de tiempo de ticks
     ' para c/tick ver si hay un evento si hay enviarlo...el problem ason lso retardos
     ' TOCA VARIAS PISTAS EJEC
     'TickPlay = TickChico por default si quiero cambiar la velocidad debo cambiar el TickChico
     'o sea se grabasiempre con elTick mas chico que es para veloc=240 y el valor del  tresillo
     '
     Print #1,"' -------------------------------------------------------------------------------"
     Print #1,"'      P L A Y   T O C A  A L L - P L A Y  D E  E J E C U C I O N E S  M I D I  I N"
     Print #1,"' ------------------------------------------------------------------------------"
     '------------------abrir ports
     Dim As Integer kp,ip
     Dim As UShort bendx
     Var porterror=Err
     For ip=1 To topeEjec
          
          kp=CInt(pmEj(ip).portout)
          
          '   Print #1,"midiout ",k1, *nombreOut(k1)
          If InStr(*nombreOut(kp),"Microsoft")>0 And  PORT_MICROSOFT=0 Then
               Print #1,"No se usa Microsoft"
               Exit sub
          Else
               If listoutAbierto( kp) = 0 Then
                    If listoutCreado( kp)=0 Then
                         midiout(kp) = rtmidi_out_create_default ( ) '' es como un new RtMidiOut()
                         listoutCreado( kp)=1
                    End If
                    open_port midiout(kp),kp, nombreOut(kp)
                    porterror=Err
                    listoutAbierto( kp) = 1
                    Print #1,"abro ",*nombreOut(kp)
                    porterrorsub(porterror)
                    
               Else
                    Print #1,"ya abierto ",*nombreOut(kp)
                    porterror=0
               End If
          End If
          
     Next ip
     Sleep 5
     '------------------------------
     'Print #1,"PlayTocaAll 1"
     If ubiejec=0 Then
          ntoca=*nt  ''' almacena tocatope la cant max de ejecuciones o archivos cargados
     End If
     Dim  As Long j=0,k=0,partes,cuenta=0,pis=0
' deltallave -> indica el primer on , el tiempo anterior es el delta entre pistas
     Dim As UByte dato1,dato2, dato3
     ReDim MidiDatos(1) As miditxtsalida
     ' cargo retardos de ejecucion ?? y no los usé para nada??
     'For j=1 To 32
     ' espera(j)=tocaparam(j).delta ' empieza siemrpe por la 2
     'Next j
     'Print #1,"PlayTocaAll 2"
     '--------------play TOCA
     
     
     'ChangeProgram ( 1, ntoca, 0)
     ' todas las pistas empiezan en el mismo Timer
     If play=SI Or playb=SI Or Cplay=SI  Then
          Print #1," USANDO STARTMDI EN EJECUCION PARA timex(01)"
          timex(01)=STARTMIDI
     Else
          timex(01)=Timer
     End If
     
     For j=2 To 32
          timex(j)=  timex(01)
     Next j
     
     'Print #1,"PlayTocaAll 3"
     
     ''Print #1,"=====> EN PLAY StartPlayejec ",StartPlayejec
     Dim  topeDuranteGrabacion As Integer
     'Print #1,"nPLAY VERDE: maxgrb ",maxgrb
     'canal=1 ' por ahora
     portsal=0 ' por ahora ???
     
     'Print #1,"playtoca maxgrb ", maxgrb
     'Print #1,"playtoca tocatope ", tocatope
     'If GrabarEjec=GrabarpistaEjecucion Then
'          If   tocatope >1 Then
'               topeDuranteGrabacion=tocatope-1
'               'Print #1,"tocatope -1/ topeDuranteGrabacion"; topeDuranteGrabacion
'          End If
'     Else
          topeDuranteGrabacion=tocatope '' CUANDO NO SE GRANA, LOS 2 TOPES SON IGUALES A tocatope
          
'     End If
     Dim As Integer prox=2
     'Print #1,"PlayTocaAll 4"
     Print #1,"topeDuranteGrabacion ", topeDuranteGrabacion, " PISTAS"
     'For pis=1 To topeDuranteGrabacion
     '     Print #1,"ON patch pis canal ",      , pis,tocaparam(pis).canal
     '     Print #1,"tocaparam(pis).portout ",tocaparam(pis).portout
     '     Print #1,"tocaparam(pis).patch ",tocaparam(pis).patch
     '
     '      ChangeProgram ( tocaparam(pis).patch , tocaparam(pis).canal, tocaparam(pis).portout)     '
     '
     'Next pis
     '''TickPlay=TickChico*tiempoPatronEjec/240
     '' hafcemos tickplay igual a tickusuario de playcancion la misma formula a ver que pasa
     Dim As Double  tickPlay=(60/(tiempoPatron*PPQN))/FactortiempoPatron ''''tickUsuario=0.01041666 * 240/tiempoPatron

     tickUsuario=tickPlay  
     ' SI TEMPOPATRON O VELOCIDAD ES 240 LA SEMIFUSA VALE ESO 0.01041666
     ' SI TIEMPOPATRON VALE 60 LA SEMIFUSA VALE X 4= 0,0416666
     'Print #1,"TickPlay "; tickPlay
     ' para grabacion MIDI HEMOS USADO UN TICK DE 0.01, LA DE PLAY CANCION ES 0.01 O SEA ELDOBLE
     ' LUEGO PARA ACELERAR DIVIDIREMOS POR 2
     'tickPlay=tickPlay*2 ' ASI LLEGAMOS A 0.005 EL TICKCHICO DE ANTES EN ROLLDEC
     ' no hay caso no cambia nada el play deberia modificar los datos ???
     ' los tiempos son fijos la unica forma seria cambiar sus valores
     ' lo que debo hcer es restar una cantidad de ticks fijos a cada
     ' timex(kply)  por ejemplo timex(kply) - xcant * tickchico
     ' timex(kply) +  x3H * Tickchico
     Dim resta  As Double
     '************************************************************************
     'Print #1,"empieza el play de ejec, maxgrb, PARAR_PLAY_EJEC ", maxgrb,PARAR_PLAY_EJEC
     '************************************************************************
     Dim As Single ajuste=1
     '''Dim As integer  dato3integer 
     'Print #1,"playTocaAll jToca=maxgrb, kply=topeDuranteGrabacion ";maxgrb, topeDuranteGrabacion
     'los archivos de ejec tienen distintas longitudes al cargarlos se normaliza a la mayor
     ' volvimos aponer maxgrb en el redim ver como funciona porque teniamos un 384 mil
     ' deberiamos hacer el redim con un % mas 2 por ejemplo asi estamos con 2 veremos
     ' ADAPTAMOS PARA QUE TOQUE EN UNA ZONA DETERMINADA POR PASOZONA1 Y 2 DE UNA EJECUCION DE
     ' PLAY CANCION SUPONEMOS QUE SE MARCAN LOS TICK DESDE HASTA 0.3502
     Dim As Integer COMIENZO , FINAL
     If pasoZona1 > 0 Then
          comienzo = pasoZona1
     Else
          comienzo = 1
     End If
     If pasoZona2 > 0 Then
          final = pasoZona2
     Else
          final = maxgrb
     End If
     If GrabarEjec =GrabarPistaEjecucion Then
          CantTicks=CantMin * PPQN * tiempoPatron ''CantMin=15 lo haremos ajsutable por el usuario
          final=CantTicks -1000
     EndIf
     Print #1,"ENTRO A PLAYTOCAALL O EJECS ,comienzo, final ", comienzo, final, Timer
     For jToca=comienzo To final ' se calcula al cargr los archivos de ejec EJE X POSICION O TIEMPO
          If jply > 0 Then
               jToca=jply
          End If
          If PARAR_PLAY_EJEC = SI  Then
               For kply =1 To topeDuranteGrabacion
                    portsal=pmEj(kply).portout
                    alloff( pmEj(kply).canalsalida,portsal )
                    allSoundoff( pmEj(kply).canalsalida, portsal )
               Next  kply
               PARAR_PLAY_EJEC=NO
               Parar_De_Dibujar=NO
               playEj=NO
               Exit For
          End If
''dim As integer dato3entero          
          
          For kply =1 To topeDuranteGrabacion ' PISTAS
               
               ' este cambio de patch anda bien no produce retardo por ahora y se hace cada
               ' vez que cambio de kply en un bariddo vertical de una posicion dada
               ' verificar esto en play cancion donde creo daba retardo ver,,,,ÇÇÇ 04-06-2022
               
               ' con LoopBe Internal MIDI" no puedo hacer change program si esta conectado
               ' ZynAddSubFx... nose si con otro tipo de sintetizador que reciba patch se podrá
               ' o solo es problema de LoopBe Internal MIDI seguir probando a ese sinte solo
               ' se envia canales , la configuracionde instrumentos y bancos se carga y graba
               ' en ZynAddSubFX

               'If  jToca=comienzo Then
               ' Print #1,"tocaparam(kply).canal ","tocaparam(kply).canal "
              ''  Print #1,"ajuste, pmEj(kply).vol, pmEj(kply).vol/127 ", ajuste, pmEj(kply).vol, pmEj(kply).vol/127
               'EndIf    

               ''If ajuste < 1 Then
               ''   Print #1,"pmEj(kply).vol , ajuste ",pmEj(kply).vol,ajuste
               ''EndIf
               If CheckBox_GetCheck( cbxejec(kply)) = 0 Or  jToca > tocaparam(kply).MaxPos Then 
                    Continue For ' saltear no tocar
               End If

               If CheckBox_GetCheck( cbxejec(kply))= 1 And jToca=comienzo Then ' solo al principio
                    If  InStr (*nombreOut(tocaparam(kply).portout),"LoopBe Internal MIDI") = 0  Then
                         ChangeProgram ( tocaparam(kply).patch , tocaparam(kply).canal, tocaparam(kply).portout)
                         Paneo (tocaparam2(kply).pan, tocaparam(kply).canal,tocaparam(kply).portout)
                         Eco   (tocaparam2(kply).eco, tocaparam(kply).canal,tocaparam(kply).portout)
                         Chorus(tocaparam2(kply).coro,tocaparam(kply).canal,tocaparam(kply).portout)
                         
                         ' Print #1,"CHANGE kply, .canal, .portout) "; kply, tocaparam(kply).canal, tocaparam(kply).portout
                    End If
               End If 
               '    If kply = topeDuranteGrabacion And CheckBox_GetCheck( cbxgrab(tocatope))= 1 Then
               '            ChangeProgram ( tocaparam(tocatope).patch , tocaparam(tocatope).canal, tocaparam(tocatope).portout)
               '    EndIf
               ' TickPlay 14-07-2022
 
               dato1=Toca(kply).trk(jToca).modo
               dato2=Toca(kply).trk(jToca).nota
               dato3=Toca(kply).trk(jToca).vel
                  
               If dato1 = 144 Then
                ajuste = pmEj(kply).vol/127
                ''Print #1,"pmEj(kply).vol ";pmEj(kply).vol
                ''Print #1,"144 pista playtoca, dato3 que viene, y ajuste  ",kply, dato3, ajuste
                dato3=dato3 * ajuste
                '''dato3=CUByte(dato3integer) ' ajustamos volumen desde control
               '' Print #1,"144 pista playtoca, dato3 con ajuste, y ajuste ",kply, dato3, ajuste

               EndIf
               portsal=pmEj(kply).portout '04-05-2022
               
               ''If dato1 = 144 Then
               ''  Print #1,"pista playtoca, dato3 ajustado ",kply, dato3
               ''EndIf
               If  dato1 =0 Or dato1=1  Then ''por compatibilidad sigue el caso 1
                    duracion (timex(kply) ,TickPlay) ' si es cero no 1 no hay duracion es acorde
                    timex(kply)=timex(kply) + TickPlay 'jmgtiempo
               EndIf               
               ' PARA CALCULO DE RETARDO DEL INICIO DE PLAY CANCION RESPECTO PLAYTOCAALL
               ' HABILITAMOS SOLO PARA PRUEBAS ,tenemos 2.7 mseg de retardo ,medio Tick (5mseg)
               ' If  jToca=1 Then
               '  Print #1, "playTocaAll inicio datos:", Timer
               'EndIf
               '--------------------------------------
               'Print #1,"dato1", dato1
               Select Case  dato1
               Case 144 ' on
                    noteon dato2,dato3,tocaparam(kply).canal, tocaparam(kply).portout, 1,1 'message(3) ' noter vel canal
                    ''Print #1,"ON ",dato2,dato3,pmEj(kply).canalsalida, pmEj(kply).portout
               Case 128 'off
                    noteoff dato2,dato3,tocaparam(kply).canal ,tocaparam(kply).portout,1,1 'message(2)'
                    ''Print #1,"OFF ",dato2,pmEj(kply).canalsalida ,pmEj(kply).portout
               Case 224 To 239
                    bendx=dato3*128+dato2
                    pitchbend bendx,tocaparam(kply).canal,tocaparam(kply).portout 
               End Select
               
          Next kply
          ''''Sleep 1,1 ' para que corranmas de un thread ¿??? 20-06-2022 porque lo puse?
     Next jToca
''--------------------------------------FIN PLAY --------------------
     ''jToca=0
     playEj=NO
     
     Parar_De_Dibujar=NO
     If instancia=ARG7_NOMBRECANCION Or instancia= ARG107_FICTICIO Then ''' Or instancia < 3 Then
          ' las instancias son formas de cargar roll
     Else
          SetGadgetstate(BTN_MIDI_EJECUTAR,0)
     End If
     ''Sleep 1
     
     For kply =1 To topeDuranteGrabacion
          
          If CheckBox_GetCheck( cbxejec(kply))= 1 Then
               ' tpcar
          Else
               Continue For ' saltear no tocar
          End If
          If playb > 0 Or Cplay > 0 Then
          Else
              If GrabarEjec =GrabarPistaEjecucion Then ' MIENTRAS SE GRABA UNA PISTA NO CERRAR LOS PORTS
              Else
                 portsal=tocaparam(kply).portout
                 alloff( tocaparam(kply).canal,portsal )
                 allSoundoff( tocaparam(kply).canal, portsal )
              EndIf
          End If
     Next kply
     If   GrabarEjec =PatronDeEjecucionCompleto Then
          Dim rta As String
          rta= InputBoxJmg("Guardo esta ejecucion", "SI O NO", "SI", ES_MULTILINE + ES_AUTOVSCROLL,0  )
          '( USTRING, Message , DefaultString, flag ,  flag2, hParentWin as Hwnd = 0)
          rta = UCase(Trim(rta))
          Select Case  rta
          Case  "SI", "S"
               GrabarEjec = GrabarPatronaDisco ' ORDEN DE GRABAR A DISCO
               
          Case  "NO", "N", ""
               GrabarEjec = HabilitaGrabar ' ORDEN DE  NO GRABAR
          Case Else
               GrabarEjec = HabilitaGrabar ' ORDEN DE  NO GRABAR
               
          End Select
          
     End If
     Parar_De_Dibujar=NO
     playEj= NO
     Sleep 20,1
     '------------------- cerrando ports
     If playb > 0 Or Cplay > 0 Then
     Else
          If  GrabarEjec =GrabarPistaEjecucion Then
          Else
              For ip=1 To topeEjec
                   kp=pmEj(ip).portout
               '   Print #1,"midiout ",k1, *nombreOut(k1)
                   alloff( pmEj(ip).canalsalida,kp )
                   allSoundoff( pmEj(ip).canalsalida,kp )
               ''Print #1,"desmarco ",*nombreOut(k1)
                   listoutAbierto(kp)=0
                   close_port midiout(kp)
                   listoutAbierto( kp) = 0
          Next ip
          EndIf
     End If
     '----------------
     Exit Sub
     
     fail:
     Dim errmsg As String
     If  Err > 0 Then
          errmsg = "FAIL Error PlayTocaAll" & Err & _
          " in function " & *Erfn & _
          " on line " & Erl & " " & ProgError(Err)
          Print #1, errmsg
          Print #1,"PLAYTOCAALL KPLY JTOCA "; kply, jToca
''''Print #1," ubound (Toca(k).trk,1 ) ",UBound (Toca(k).trk ,1)
'''Print #1," ubound (Toca(k).trk,2 ) ",UBound (Toca(k).trk ,2)
     End If
     
End Sub

Sub VerCompasTicksEjecucion()
     'ver como en unteclado una pantalla queindique compas:tiempo:ticks
     ' la cual puede usarse para marcar principio y fin de reproduccion y limites de corte
     ' para generar un patron
     
End Sub
'-------------------------------------------
Sub EditarPatronEjecucion()
     
End Sub
'-------------------------------------------
Sub  CrearSecuenciaPatrones()
     ' casos posibles
     ' 1) tomar una ejecucion por  midi o pista manual existente y grabarla como FUTURO patron asi como está.
     ' 2) cortar la ejecucion o pista manual y convertirla en patron
     ' 3) definir un patron a partir de parametros como duracion o cantidad de compases.
     ' 4) cargar patron en un determinado punto
     ' 5) repetir patron, fisicamente (copiar) o logicamente(loop play).
     ' 6) ordenar en un plano (una ventana) los  patrones para ejecutar en ese orden y para ello
     '   despues de ordenado pulsar un boton de plasmar la secuencia, que haria unir todos esos
     '   patrones ordenados toquen en el orden dado , como en la lectura de una pagina en vez de palabras
     '   patrones.
     ' 7) usar el help con el mouse para saber que hay en cada patron saldra un globito con la info
     ' ese globito toma la identificacion del patron y muestra su nro, nombre ,instrumento etc,,,
     ' 8) usar botones con label que sera un nro y letras como las usadas en canciones A,A,B,B,AA
     ' 9) Poder mover los botones dentro de una grilla que representara el orden deseado de ejecucion
     ' 10) para todo esto crear una venta separada que muestre los botones de la ejecuion presente
     '11) poder copiar el resultado del armado de patrones como una pista nueva de ejecuciones
     ' Y SI HACEMOS TODO EN FORMATO TEXTO??
     ' NRO-PATRON, NRO-PATRON, CORCHETES PARA REPETICON NRO PARA REPETICION
     ' -------------
     'implementacion ya crea unboton lo mueve y lo deja donde se desea
     ' falta un evento que lo selecciones y deseleccione...
     ' dragar patrones, crearlos darles nombre grabarlos etc etc  paso a paso
     'hwndPatronEjec =OpenWindow("PAtrones Ejecucion ",100,100,ANCHOSYSTEM*0.5 ,ALTOSYSTEM*0.5,WS_VISIBLE , WS_EX_NOPARENTNOTIFY  OR WS_EX_ACCEPTFILES Or WS_EX_TOPMOST)
     'ButtonGadget(1,ANCHOSYSTEM*0.5 ,140 ,40 ,40,"[X]")
     ' WS_VISIBLE, WS_EX_TOPMOST
     Dim As  Long parar=0
     '#define EventMouseMove &H200
     Type  punto
          As Long x
          As Long y
     End Type
     Dim pun As  punto
     Dim  p As  Any Ptr
     p=@pun
     '' => desde acaecho con tool del ruso no anda muy bien
     hwndPatronEjec=OpenWindow("Patrones Ejecucion",100,50,ANCHOSYSTEM*0.5,ANCHOSYSTEM*0.5,WS_VISIBLE, WS_EX_TOPMOST )
     
     ButtonGadget(1,ANCHOSYSTEM*0.5 -30,0,20,20,"[X]")
     '    SetForegroundWindow(hwndPatronEjec)
     
     
     Do
          Var eventP= waitEvent
          Select Case  eventP
          Case EventMouseMove
               'If EventKEY And MK_LBUTTON Then
               '? "Left Button press AND mousemove"
               '? "MOUSE: " & MouseX & "  " & MouseY
               If GetCursorPos(p)  And parar=0   Then
                    ScreenToClient(hwndPatronEjec, p)
                    Print #1, "mousex,mousey ", pun.x,pun.y
                    ButtonGadget(2,pun.x,pun.y,40,20,"P-01")
               End If
          Case EventLBDown
               parar=1
          Case EventRBDown
               parar=0
          Case eventgadget
               If eventnumber()=1  Then
                    Close_Window(hwndPatronEjec)
                    Exit Do
               End If
               
          End Select
          
     Loop
     
     
     
     
     
End Sub
'
Sub EscribirMidiSobreRoll ( notamidi() As notacallback, durafig() As Double, _
     ByRef contid As Integer)
     ' sesupone maximo doce notas doce on y doce off
     ' TODO ESTO LO PASARE A RollCallback
     
     
     
     
End Sub

' ---------------------------------------
' error

errorrtmidi:

Dim As Integer er1, ErrorNumber1, ErrorLine1
ErrorNumber1 = Err
ErrorLine1 = Erl

If ErrorNumber1 > 0 And ContadorError < 101 Then
     
     Print #1,"------------------------------------"
     ContadorError = ContadorError+1
     Print #1,"ErrorRTMIDI ContadorError ",ContadorError
     Print #1,"ErrorNumber1 ",ErrorNumber1
     Print #1,"progerror ", ProgError(ErrorNumber1); " on line ";ErrorLine1
     Print #1,"Error Function: "; *Erfn()
     
End If
Print "error number: " + Str( Err ) + " at line: " + Str( Erl )




