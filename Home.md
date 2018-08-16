Welcome to the prueba.txt wiki!
Archivo Fisico:

.....A..........T.Nombre++++RLon++TPdB......Funciones+++++++++++++++++++++++++++ ...+... 9 ...+... 0     
*************** Principio de datos **********************************************************************
                                                                                                         
     A          R REGNEG                                                                                 
     A            NOMBRE        10A         TEXT('NOMBRE DEL EMPLEADO')
					    COLHDG('Nombre.') 
     A            APELLIDO      10A         TEXT('APELLIDOS  EMPLEADO')                                  
     A            IDENTIFI      10S 0       TEXT('IDENTIFICACIÓN')                                       
     A          K IDENTIFI                                                                               
****************** Fin de datos *************************************************************************
***********************************************************************************************************************************************************************
... 1 ...+... 2 ...+... 3 ...+... 4 ...+... 5 ...+... 6 ...+... 7 ...+... 8

*  Directivas de Compilacion                                    
  Ctl-Opt Option( *NoDebugio ) DftActGrp( *No ) DatFmt( *YMD );  
* INDICA.: 90 - SFLDSP           92 - SFLCLR                        
*          91 - SFLDSPCTL        93 - SFLEND                        
 Definicion de Archivo Entrada de Datos por Pantalla DSPF      
Dcl-f PCCDSMTOPR Workstn Sfile(SflDsp:Nrr01);                  
 Definicion de Archivos usados en el Programa                  
Dcl-f PCCFFPARCL Keyed Usage(*Input:*Output:*Update:*Delete) ; 
  Dcl-Pr Encabezado      End-pr;                              
  Dcl-Pr CargarSubfile   End-pr;                              
  Dcl-Pr Crear           End-pr;                              
  Dcl-Pr Consultar       End-pr;                              
  Dcl-Pr Eliminar        End-pr;                              
  Dcl-Pr Cambiar         End-pr;                              
  Dcl-Pr Posiciona       End-pr;                              
  //Dcl-Pr Centrar         End-pr;                            
  Dcl-Pr Limpia_SubFile  End-pr;                              
  Dcl-Pr Buscar_Datos    End-pr;                              
D Pr_Mostrar_Canal...                                         
D                 Pr                  ExtPgm('WWWRLSTCAN')    
D P_Canal                        3A                           
D Pr_Mostrar_CodServ...                                       
D                 Pr                  ExtPgm('STIRLSTSER')    
D P_serv                         3A                           
D Pr_Mostrar_CodTrx...                                        
D                 Pr                  ExtPgm('STIRLSTTRX')                    
D P_Trx                          4A                                           
D P_Servi                        3A                                           
 * ===================================================================*       
 * Procedimiento para validar campos                                  |       
 * ===================================================================*       
D ValidarCampos   Pr                                                          
 * ===================================================================*       
 * Variables de Trabajo del Programa                                  |       
 * ===================================================================*       
  Dcl-S  wPMsg    Char(50);                                                   
  Dcl-S  Pposic  Zoned(05);                                                   
  Dcl-S  Contador Zoned(05);                                                  
  Dcl-S  WSERV    CHAR(3);                                                    
  Dcl-S  Ok    Ind;                                                           
  Dcl-S  wValidar Zoned(01);                                                  
 * ===================================================================*       
 * Estructura de de Datos del Sistema                                 |       
 * ===================================================================*       
  Dcl-Ds Sys    Psds;                                                     
      Pgm       *Proc;                                                    
      Status    *Status;                                                  
      Usuario   Char(10) Pos(254);                                        
      Job       Char(10) Pos(244);                                        
  End-Ds;                                                                 
 * ===================================================================*   
 * Estructura de Punteros                                             |   
 * ===================================================================*   
D PTR             S               *   Inz(%ADDR(*IN))                     
D IND             Ds                  Based(PTR)                          
D IndObliga                     50A   Overlay(IND:45)                     
 * ===================================================================*   
 * Definicion de Variables del Programa                               |   
 * ===================================================================*   
 * Contador de lineas para Trabajar con SubFile                       |   
  Dcl-s Nrr01  Zoned(4:0);                                                
  Dcl-s W_CodCan CHAR(3);                                                 
  Dcl-s W_CodSer CHAR(3);                                                 
  Dcl-s W_CodTrx CHAR(4);                                               
 * Variables de Trabajo                                               | 
  Dcl-S IndDatosOk  Ind;                                                
  Dcl-S IndCam      Ind;                                                
 * Definicion de Datos VariaMess del Programa                         | 
  Dcl-s W_Canal      Zoned(02)  Inz(3);                                 
 * ===================================================================* 
 * BLOQUE PRINCIPAL DEL PROGRAMA                                      | 
 * ===================================================================* 
                                                                        
  Ppgm = Pgm;                                                           
  Dow (*In12 = *Off);                                                   
    Write Encab;                                                        
    Write Funcion;                                                      
                                                                        
    CargarSubfile();                                                    
                                                                        
 * Muestra Control del Sub-File de Registros en Pantalla            -*  
                                                                        
    *In91=*On;                                       
    ExFmt SflCtl;                                    
    *In91=*OFF;                                      
    If (*In12 = *Off) and (*In03 = *Off);            
        Select;                                      
          When *In06=*On;                            
            Crear();                                 
            Clear P_Msg;                             
          When *In05=*On;                            
            Clear SflOpc;                            
            Clear P_Msg;                             
            CargarSubfile();                         
          Other;                                     
            If Nrr01>*Zeros;                         
               ReadC SflDsp;                         
               DoW %Eof()=*Off;                      
                 Clear P_Msg;                        
                 Select;                             
                   When SflOpc='2';                  
                     Cambiar();   //*- Ejecuta Modificacion de Registro   
                   When SflOpc='4';                                       
                     Eliminar();  //*- Ejecuta Eliminacion de Registro    
                   When SflOpc='5';                                       
                //   Consultar(); //*- Ejecuta Consulta del Registro      
                   Other;                                                 
                     P_Msg = '* Opción ingresada no es válida *';         
                 EndSl;                                                   
                 ReadC SflDsp;                                            
               EndDo;                                                     
            EndIf;                                                        
        EndSl;                                                            
    EndIf;                                                                
  EndDo;                                                                  
  *InLr = *On;                                                            
 * ===================================================================*  
 * Rutina para Cargar el Sub-file                                     |  
 * ===================================================================*  
  Dcl-Proc CargarSubfile;                                                
 * Inicializar campos del SubFile                                        
    Limpia_Subfile();                                                    
 * Cargar Registros del Archivo                                          
       Setll *Loval PCCFFPARCL ;                                         
       Read(N) PCCFFPARCL ;                                              
       DoW %Eof()=*Off;                                                  
         If  EstadoReg <> '*';                                           
           Nrr01 +=1;                                                    
           SFLCNS     = CONSUMIDOR ;                                     
           SFLTRX     = CODTRX     ;                                     
           SFLSERV    = CODSERVI ;                                       
           SFLCANAL   = APLICACION ;                                     
           SFLLOGCNL  = LOG;                                             
           SFLINDITC  = INDITC;                                          
           SFLLOGITC  = LOGITC ;                                         
           If estadoreg = 'I';                                           
              SFLEDOREG  ='Inactivo';                                  
           Else;                                                      
             SFLEDOREG  ='Activo  ';                                  
           Endif;                                                     
           Write SflDsp;                                              
        EndIf;                                                        
           Read(N) PCCFFPARCL;                                        
       EndDo;                                                         
       If Nrr01>*Zeros;                                               
          *In90=*On; //SFLDSP                                         
          *In93=*On; //SFLCLR                                         
       Else;                                                          
          *In90=*Off;                                                 
          *In93=*Off;                                                 
          Write Info1;                                                
       EndIf;                                                         
    //EndIf;                                                          
  End-Proc;                                                           
 * ===================================================================*    
 * Inicializa y Limpia Variables del SubFile antes de Cargar          |    
 * ===================================================================*    
  Dcl-Proc Limpia_Subfile;                                                 
    Clear Nrr01;                                                           
    Clear SflOpc;                                                          
    *In92=*On;                                                             
    *In51 = *Off;                                                          
    Clear Nrr01;                                                           
    Write SflCtl;                                                          
    *In92=*Off;                                                            
  End-Proc;                                                                
 * ===================================================================*  
 * Procedimiento para Crear Registros en el Archivo  PCCFFPARCL      -*  
 * ===================================================================*  
  Dcl-Proc Crear;                                                        
    Clear *In;                                                           
    Clear Info2;                                                         
    FunPgm = '** Crear Registro **';                                     
    *in80 = *Off;                                                        
    *in61 = *ON ;                                                        
    *in51 = *ON ;                                                        
    Dow  (*In12 = *Off);                                                 
      Write Encab;                                                       
      Write Funcion2;                                                    
      Write Info2;                                                       
      ExFmt Info2;                                                       
        If *In04 = *On;                                                  
           ListarValores_F4();                                           
           Iter;                                                         
        EndIf;                                                           
      Dow  *In12 = *Off and WCONSUM <> *blanks and WCDOTRX <> *blanks                                                           
		and WSERVIDOR <> *blanks ;     
   Chain (WCONSUM:WCDOTRX:WSERV)PCCFFPARCL;                   
   If Not %Found();                                           
     ValidarCampos();                                         
     If wValidar = 0;                                         
                                                              
  CONSUMIDOR     = WCONSUM ;                                  
  CODTRX         = WCDOTRX ;                                  
  CODSERVI       = WSERVIDOR ;                                
  APLICACION     = WCDOAPLCNL ;                               
  SISTEMA        = WCANAL;                                    
  LOG            = WARCLOGCNL ;                               
  INDITC         = WINDITC ;                                  
  LOGITC         = WARCLGITC ;                                
  ESTADOREG      = 'A';                                       
  USRCREA        = Usuario ;                                  
  FECHACREA  = %Int(%Char(%Date():*Iso0));                    
  horaCREA   = %Int(%Char(%Time():*Iso0));                    
       wInfo='El registro será Adicionado al PCCFFPARCL  ';   
       wInfo1='Presione Intro = Continuar o F12 = Cancelar '; 
                               
              ExFmt WinInfo;                                    
              Select;                                           
                When *In12 = *On;                               
              //Write  RCODIN;                                  
                  *In12 = *Off;                                 
                  Iter;                                         
                Other;                                          
              Write  REGPARCL ;                                 
                  *In12 = *ON;                                  
              EndSl;                                            
            Else;                                               
              *In12 =*On;                                       
              Leave;                                            
            EndIf;                                              
          Else;                                                 
            wInfo='Registro ya Existe, No se Adiciona';         
            wInfo1='Presione Intro para continuar';             
            ExFmt WinInfo;                                      
            Leave;                                              
        Endif; 
    EndDo;     
  EndDo;       
  *In12 = *Off;
End-Proc;      

 * ===================================================================*   
 * Procedimiento para Validar Campos                                 -*   
 * ===================================================================*   
P ValidarCampos   B                                                       
                                                                          
  /Free                                                                   
    IndObliga = *Zeros;                                                   
    wValidar = 0;                                                         
**                                                                        
    *In80 = *Off;                                                         
P ValidarCampos   E                                                       

* ===================================================================*
* Procedimiento para Cambiar o Modificar el Registro Seleccionado   -*
* ===================================================================*
 Dcl-Proc Cambiar;                                                    
   buscar_Datos();                                                    
   If Ok = *On;                                                       
     Clear *In;                                                       
     *in55 = *on;                                                     
     FunPgm = '**  Modificación  **';                                 
     Dow  (*In12 = *Off);                                             
       Write Encab;                                                   
       Write Funcion2;                                                
       ExFmt Info2;                                                   
       If (*In12 = *Off) and (*In03 = *Off);                          
         Chain (WCONSUM:WCDOTRX:WSERV)PCCFFPARCL;                     
           If %Found();                                               
              CONSUMIDOR  =  WCONSUM    ;                             
              CoDTRX      =  WCDOTRX    ;                             
              APLICACION  =  WCDOAPLCNL ;                             
              CODSERVI    =  WSERV      ;                             
                                                                      
             LOG         =  WARCLOGCNL ;                           
             INDITC      =  WINDITC    ;                           
             LOGITC      =  WARCLGITC  ;                           
             EstadoReg   =  Wedoreg    ;                           
                                                                   
                                                                   
       USRMODIF   = Usuario ;                                      
       FECHAMODIF = %Int(%Char(%Date():*Iso0));                    
       horaMODIF  = %Int(%Char(%Time():*Iso0));                    
            wInfo='El registro será Modificado en PCCFFPARCL  ';   
            wInfo1='Presione Intro = Continuar o F12 = Cancelar '; 
            ExFmt WinInfo;                                         
            If (*In12 = *Off);                                     
              Update REGPARCL ;                                    
              Leave;                                               
            Endif;                                                 
          Endif;                                                   
      EndIf;                                                       
    EndDo;                                                         
    *In12 = *Off;                                                  
   Else;                                                              
     wInfo='Selecciono un Registro que no esta *Activo*';             
     wInfo1='Presione Intro = Continuar o F12 = Cancelar ';           
     ExFmt WinInfo;                                                   
   Endif;                                                             
 End-Proc;                                                            
* ===================================================================*
* Procedimiento para Consultar Registro Seleccionado                -*
* ===================================================================*
 Dcl-Proc Consultar;                                                  
   Buscar_Datos();                                                    
   If Ok = *On;                                                       
     Clear *In;                                                       
     *In55 = *On;                                                     
     *In56 = *On;                                                     
     *In80 = *On;                                                     
     FunPgm = '**   Consultar    **';                                 
     Dow  (*In12 = *Off);                                             
       Write Encab;                                                   
       Write Funcion2;                                                
       ExFmt Info2;                                                      
       If (*In12 = *Off) and (*In03 = *Off);                             
       EndIf;                                                            
     EndDo;                                                              
     *In12 = *Off;                                                       
   Else;                                                                 
     wInfo='Selecciono un Registro que no esta *Activo*';                
     wInfo1='Presione Intro = Continuar o F12 = Cancelar ';              
     ExFmt WinInfo;                                                      
   Endif;                                                                
 End-Proc;                                                               
* ===================================================================*   
* Procedimiento para Eliminar Registro Seleccionado                -*    
* ===================================================================*   
 Dcl-Proc Eliminar;                                                      
    Chain (SFLCNS:SFLTRX:SFLSERV)PCCFFPARCL;                             
   If %Found()  and  EstadoReg = 'I' ;                                   
 /// If (Inestad  = 'A');                                                
     If (ESTADOREG = 'A');                                               
      EstadoReg = 'I';                                                 
/// Else;                                                              
//    EstadoReg = '*';                                                 
    Endif;                                                             
    update REGPARCL;                                                   
  Else;                                                                
    wInfo='Selecciono un Registro que esta *Activo*';                  
    wInfo1='Presione Intro = Continuar o F12 = Cancelar ';             
    ExFmt WinInfo;                                                     
  Endif;                                                               
End-Proc;                                                              
===================================================================*  
Buscar Datos para Consulta y Modificacion Registro Seleccionado   -*  
===================================================================*  
Dcl-Proc Buscar_Datos;                                                 
  Chain (SFLCNS:SFLTRX:SFLSERV)PCCFFPARCL;                             
         If %Found() ;                                                 
                WCONSUM    =  CONSUMIDOR ;                             
                WCDOTRX    =  CODTRX     ;                             
                 WCDOAPLCNL =  APLICACION ;                               
                 WSERVIDOR  =  CODSERVI   ;                               
                 WARCLOGCNL =  LOG        ;                               
                 WINDITC    =  INDITC     ;                               
                 WARCLGITC  =  LOGITC     ;                               
                 Wedoreg    =  ESTADOREG  ;                               
                                                                          
     Ok = *On;                                                            
   Else;                                                                  
     Ok = *Off;                                                           
   Endif;                                                                 
                                                                          
 End-Proc;                                                                
* ===================================================================*    
* --------------------------------------------------------------          
* Procedimiento: ListarValores_F4                                         
* Descripción..: Lista los valores del campo seleccionado                 
*                dependiendo de los valores que se encuentren en un       
*                archivo previamente seleccionado.                        
 * ---------------------------------------------------
                                                      
PListarValores_F4...                                  
P                 B                                   
DListarValores_F4...                                  
D                 Pi                                  
 /Free                                                
     Select;                                          
        When NOMCAMPO = 'WCDOAPLCNL';                 
             W_CodCan = WCDOAPLCNL;                   
             Pr_Mostrar_Canal(W_CodCan);              
             WCDOAPLCNL = W_CodCan;                   
                                                      
             When NOMCAMPO = 'WSERVIDOR';             
                  W_CodSer = WSERVIDOR;               
                  Pr_Mostrar_CodServ(W_CodSer);       
                  WSERVIDOR = W_CodSer;               
                                                      
                  When NOMCAMPO = 'WCDOTRX';          
                       W_CodTrx = WCDOTRX;                     
                       W_CodSer = WSERVIDOR;                   
                       Pr_Mostrar_CodTrx(W_CodTrx:W_CodSer);   
                       WCDOTRX = W_CodTrx;                     
     EndSl;                                                    
                                                               
 /End-Free                                                     
P ListarValores_F4...                                          
P                 E                                            


***********************************************************************************************************************************************************************
***********************************************************************************************************************************************************************

HOPTION(*NODEBUGIO)                                                        
HDFTACTGRP(*NO)                                                            
                                                                           
 *ARCHIVO DE VENDEDORES                                                    
FNGHFFPREMPIF   E           K DISK                                         
                                                                           
 *ARCHIVO DE VENTAS                                                        
FNGHFFPRVENUF A E           K DISK                                         
                                                                           
 *ARCHIVO DE ARTICULOS                                                     
FNGHFFPRARTIF   E           K DISK                                         
                                                                           
 *ARCHIVO DE PANTALLAS                                                     
FNGHDSPRPANCF   E             WORKSTN                                      
F                                     SFILE(SBFVENTAS:REGRELATIVO1)        
F                                     SFILE(SBFART:REGRELATIVO2)           
                                                                           
DREGRELATIVO1     S              4S 0 INZ(*ZEROS)                          
DREGRELATIVO2     S              4S 0 INZ(*ZEROS)                          
DSYSTEMDS        SDS                                        
DTODO                          500                          
DUSER                           10    OVERLAY(TODO:254)     
                                                            
                                                            
                                                            
DINICIALIZARSUBF...                                         
D                 PR                                        
                                                            
DLLENARSBFL...                                              
D                 PR                                        
                                                            
DINGRESARVENTA...                                           
D                 PR                                        
                                                            
                                                            
DMODIFICARVENTA...                                          
D                 PR                                        
DCONSULTARVENTA...                                               
D                 PR                                             
                                                                 
                                                                 
DELIMINARVENTA...                                                
D                 PR                                             
                                                                 
                                                                 
                                                                 
 /FREE                                                           
   DOW *IN03 = *OFF;                                             
    TITULO1= '           BANCOLOMBIA           ';                
    TITULO2= '     ADMINISTRACION DE VENTAS    ';                
    FUNCION='F3=Salir   F6=Ingresar';                            
    WRITE ENCABEZADO;                                            
    WRITE TECLAS;                                                
    INICIALIZARSUBF();                                           
    EXFMT SBFCLVENTA;                                            
    SELECT;                                                      
     WHEN *IN06=*ON;            
       INGRESARVENTA();         
       *IN03=*OFF;              
       WHEN *IN03=*ON;          
        LEAVE;                  
        OTHER;                  
        IF REGRELATIVO1>0;      
         REGRELATIVO1=1;        
         READC SBFVENTAS;       
         DOW NOT %EOF;          
          SELECT;               
           WHEN SBFVENOPC='2';  
            MODIFICARVENTA();   
            WHEN SBFVENOPC='4'; 
             ELIMINARVENTA();   
             WHEN SBFVENOPC='5';
             CONSULTARVENTA();  
           ENDSL;               
          READC SBFVENTAS;                                      
        DOW NOT %EOF;            
         SELECT;                 
          WHEN SBFVENOPC='2';    
           MODIFICARVENTA();     
           WHEN SBFVENOPC='4';   
            ELIMINARVENTA();     
            WHEN SBFVENOPC='5';  
            CONSULTARVENTA();    
          ENDSL;                 
         READC SBFVENTAS;        
        ENDDO;                   
       ENDIF;                    
   ENDSL;                        
   SBFVENOPC=' ';                
  ENDDO;                         
  *INLR=*ON;                     
/END-FREE                        


 *  Procedimiento inicializar subfile        
                                             
PINICIALIZARSUBF...                          
P                 B                          
 /FREE                                       
   *IN97=*ON;                                
   WRITE SBFCLVENTA;                         
   *IN97=*OFF;                               
   REGRELATIVO1=*ZEROS;                      
   LLENARSBF();                              
   IF REGRELATIVO1>0;                        
    *IN99=*ON;                               
   ELSE;                                     
                                             
   ENDIF;                                    
   *IN98=*ON;                                
 /END-FREE                                   
PINICIALIZARSUBF...                          
P                 E                          
                                             
PLLENARSBF...                                 
P                 B                           
 /FREE                                        
   // SETLL *LOVAL NGHFFPRVEN;                
    SETLL (0123) NGHFFPRVEN;                  
    READ NGHFFPRVEN;                          
    DOW NOT %EOF(NGHFFPRVEN);                 
     REGRELATIVO1+=1;                         
     SBFVENTOT = TOTVEN;                      
     SBFVENIDEM = IDEMPVEN;                   
     SBFVENCOD = CODVEN;                      
     SBFVENFCH = FECVEN;                      
     WRITE SBFVENTAS;                         
     CLEAR SBFVENTAS;                         
     READ NGHFFPRVEN;                         
    ENDDO;                                    
 /END-FREE                                    
PLLENARSBF...                                 
P                 E                           
                                              
PINGRESARVENTA...                                       
P                 B                                     
DVALIDAR1         S              1B 0 INZ(*ZEROS)       
DVALIDAR2         S              1B 0 INZ(*ZEROS)       
DVALIDAR3         S              1B 0 INZ(*ZEROS)       
 /FREE                                                  
   *IN32=*OFF; //CAMBIA COLOR  ID VENTA                 
   *IN33=*OFF;                                          
   *IN30=*OFF;  // VISUALIZA TOTAL Y FECHA              
   *IN31=*OFF; // CAMBIA COLOR IDARTICULO Y DESCRIPCION 
   *IN34=*OFF; // PROTEGER CAMPOS                       
   *IN35=*OFF; // PROTEGER CODIGO ARTICULO              
   TITULO1= '            BANCOLOMBIA           ';       
   TITULO2= '         INGRESO   DE   VENTAS    ';       
   FUNCION='F3=Salir   F10=Confirmar';                  
   CLEAR CUERPO;                                        
   DOW NOT *IN03;                                       
    *IN28=*ON;//OCULTA OPC EN WDW                       
    WRITE ENCABEZADO;                                   
    WRITE TECLAS;                                       
                                                        
    WRITE CUERPO;                                                         
    EXFMT CUERPO;                                                         
    SELECT;                                                               
     WHEN *IN10=*ON;                                                      
        IF CUERPOIDVE = *ZEROS OR CUERPOIDEM=*ZEROS OR CUERPOART=*ZEROS ; 
          //MOSTRAR MENSAJE DE VACIOS                                     
          WDWMSJ1='      Hay Campo Vacios         ';                      
          WDWMSJ2='        Favor Validar          ';                      
         ELSE;                                                            
          CHAIN (CUERPOIDVE) NGHFFPRVEN;                                  
           IF %FOUND;                                                     
            *IN32=*ON;                                                    
            VALIDAR1= 1;                                                  
            ELSE;                                                         
            *IN32=*OFF;                                                   
            VALIDAR1=0;                                                   
           ENDIF;                                                         
           CHAIN (CUERPOIDEM) NGHFFPREMP;                                 
            IF %FOUND;                                                    
             VALIDAR2= 1;                                                 
             *IN29=*ON;                                     
             CUERPONOME=NOMEMP;                             
             ELSE;                                          
             *IN29=*OFF;                                    
             VALIDAR2=0;                                    
            ENDIF;                                          
           CHAIN (CUERPOART) NGHFFPRART;                    
            IF %FOUND;                                      
             VALIDAR3= 1;                                   
             *IN31=*ON;                                     
             CUERPODES=DESCART;                             
             ELSE;                                          
             *IN31=*ON;                                     
             VALIDAR3=0;                                    
            ENDIF;                                          
            IF VALIDAR1=1 AND VALIDAR2=0 AND VALIDAR3=0;    
              WDWMSJ1='      Datos Inconrrectos       ';    
              WDWMSJ2='        Favor Validar          ';    
             //MENSAJE DE DATOS INCORRECTOS                 
             ELSE;                                          
          IF VALIDAR2=0;                               
           WDWMSJ1='La Identificacion del Vendedor ';  
           WDWMSJ2='   No existe Favor Validar     ';  
           ELSE;                                       
           IF VALIDAR1=1;                              
            WDWMSJ1=' El codigo de Factura ya Existe'; 
            WDWMSJ2='        Favor Validar          '; 
            ELSE;                                      
            IF VALIDAR3=0;                             
             WDWMSJ1='El codigo de Articulo No Existe';
             WDWMSJ2='        Favor Validar          ';
            ENDIF;                                     
           ENDIF;                                      
          ENDIF;                                       
         ENDIF;                                        
        ENDIF;                                         
        IF VALIDAR1=0 AND VALIDAR2=1 AND VALIDAR3=1;   
          CODVEN= CUERPOIDVE;                          
          IDEMPVEN = CUERPOIDEM;                       
          ARTVEN=CUERPOART;                            
           FECVEN=%DEC(%CHAR(%DATE:*Iso0):8:0);       
           TOTVEN=CUERPOTOTA;                         
           WDWMSJ1='      Registro de venta        '; 
           WDWMSJ2='    Ingresado Exitosamente     '; 
           FECMOD=%DEC(%CHAR(%DATE:*Iso0):8:0);       
           HORAMOD=%DEC(%CHAR(%TIME:*HMS0):6:0);      
           USERMOD=USER;                              
           WRITE REGVEN;                              
           DOW NOT *IN12=*ON;                         
            EXFMT WDW;                                
           ENDDO;                                     
          ENDIF;                                      
         *IN32=*ON;                                   
         *IN30=*OFF;                                  
         *IN31=*ON;                                   
         *IN34=*ON;                                   
         *IN35=*ON;                                   
                                                      
   WHEN *IN03=*ON;                                    
 LEAVE;                                                                 
                                                                        
 OTHER;                                                                 
  IF CUERPOIDVE = *ZEROS OR CUERPOIDEM=*ZEROS OR CUERPOART=*ZEROS ;     
    //MOSTRAR MENSAJE DE VACIOS                                         
    WDWMSJ1='      Hay Campo Vacios         ';                          
    WDWMSJ2='        Favor Validar          ';                          
                                                                        
   ELSE;                                                                
    CHAIN (CUERPOIDVE) NGHFFPRVEN;                                      
     IF %FOUND;                                                         
      *IN32=*ON;                                                        
      VALIDAR1= 1;                                                      
      ELSE;                                                             
      *IN32=*OFF;                                                       
      VALIDAR1=0;                                                       
     ENDIF;                                                             
     CHAIN (CUERPOIDEM) NGHFFPREMP;                                     
      IF %FOUND;                                                        
       VALIDAR2= 1;                                
       *IN29=*ON;                                  
       CUERPONOME=NOMEMP;                          
       ELSE;                                       
       *IN29=*OFF;                                 
       VALIDAR2=0;                                 
      ENDIF;                                       
     CHAIN (CUERPOART) NGHFFPRART;                 
      IF %FOUND;                                   
       VALIDAR3= 1;                                
       *IN31=*ON;                                  
       CUERPODES=DESCART;                          
       CUERPOTOTA=VALART;                          
       ELSE;                                       
       *IN31=*OFF;                                 
       VALIDAR3=0;                                 
      ENDIF;                                       
      IF VALIDAR1=1 AND VALIDAR2=0 AND VALIDAR3=0; 
        WDWMSJ1='      Datos Inconrrectos       '; 
        WDWMSJ2='        Favor Validar          ';    
       //MENSAJE DE DATOS INCORRECTOS                 
       ELSE;                                          
        IF VALIDAR2=0;                                
         WDWMSJ1='La Identificacion del Vendedor ';   
         WDWMSJ2='   No existe Favor Validar     ';   
         ELSE;                                        
         IF VALIDAR1=1;                               
          WDWMSJ1=' El codigo de Factura ya Existe';  
          WDWMSJ2='        Favor Validar          ';  
          ELSE;                                       
          IF VALIDAR3=0;                              
           WDWMSJ1='El codigo de Articulo No Existe'; 
           WDWMSJ2='        Favor Validar          '; 
          ENDIF;                                      
        ENDIF;                                        
        ENDIF;                                        
      ENDIF;                                          
  ENDIF;                                              
  ENDSL;                                     
  IF VALIDAR1=1 OR VALIDAR2=0 OR VALIDAR3=0; 
   DOW *IN12=*OFF;                           
    EXFMT WDW;                               
   ENDDO;                                    
   *IN12=*OFF;                               
  ENDIF;                                     
   ENDDO;           
 /END-FREE          
PINGRESARVENTA...   
P                 E 


PCONSULTARVENTA...                                      
P                 B                                     
DVALIDAR1         S              1B 0 INZ(*ZEROS)       
DVALIDAR2         S              1B 0 INZ(*ZEROS)       
DVALIDAR3         S              1B 0 INZ(*ZEROS)       
 /FREE                                                  
   TITULO1= '           BANCOLOMBIA           ';        
   TITULO2= '        CONSULTA  DE   VENTAS    ';        
   FUNCION='F3=Salir';                                  
   WRITE ENCABEZADO;                                    
   WRITE TECLAS;                                        
   *IN33=*OFF;                                          
   *IN32=*ON;                                           
   *IN30=*OFF;                                          
   *IN31=*ON;                                           
   *IN34=*ON;                                           
   *IN35=*ON;                                           
    WRITE CUERPO;                                       
   DOW NOT *IN03;                                       
    CUERPOIDVE=SBFVENCOD;                
    CHAIN (SBFVENCOD) NGHFFPRVEN;        
    CUERPOART=ARTVEN;                    
    CHAIN (ARTVEN) NGHFFPRART;           
    CUERPODES=DESCART;                   
    CUERPOIDEM=SBFVENIDEM;               
    CHAIN (CUERPOIDEM) NGHFFPREMP;       
    CUERPONOME=NOMEMP;                   
    CUERPOFCH=SBFVENFCH;                 
    CUERPOTOTA=SBFVENTOT;                
    CUERPOFCH2=FECMOD;                   
    CUERPOHORA=HORAMOD;                  
    CUERPOUSER=USERMOD;                  
    EXFMT CUERPO;                        
                                         
   ENDDO;                                
   *IN03=*OFF;                           
 /END-FREE                               
PCONSULTARVENTA...   
P                 E  

PMODIFICARVENTA...                               
P                 B                              
DVALIDAR          S              1B 0 INZ(*ZEROS)
DCODIGOANT        S             10S 0            
 /FREE                                           
   *IN33=*ON;                                    
   *IN32=*ON;                                    
   *IN29=*ON;                                    
   *IN30=*OFF;                                   
   *IN31=*ON;                                    
   *IN34=*ON;                                    
   *IN35=*OFF;                                   
   *IN28=*ON;                                    
    TITULO1= '           BANCOLOMBIA           ';
    TITULO2= '     ACTUALIZAR       VENTAS    '; 
    FUNCION='F3=Salir   F10=Confirmar';          
    WRITE ENCABEZADO;                            
    WRITE TECLAS;                                
    CUERPOIDVE=SBFVENCOD;                        
    CHAIN (SBFVENCOD) NGHFFPRVEN;                
 CUERPOIDEM=SBFVENIDEM;                          
 CODIGOANT=ARTVEN;                               
 CHAIN (CUERPOIDEM) NGHFFPREMP;                  
 CUERPONOME=NOMEMP;                              
 CUERPOFCH=SBFVENFCH;                            
 CUERPOART=ARTVEN;                               
 CHAIN (ARTVEN) NGHFFPRART;                      
 CUERPODES=DESCART;                              
 CUERPOTOTA=SBFVENTOT;                           
DOW NOT *IN03;                                   
 WRITE CUERPO;                                   
 //FALTAN DATOS MODIFICACION                     
 EXFMT CUERPO;                                   
  SELECT;                                        
   WHEN *IN10=*ON;                               
     IF CUERPOART=*ZEROS ;                       
       //MOSTRAR MENSAJE DE VACIOS               
       WDWMSJ1='      Hay Campo Vacios         ';
       WDWMSJ2='        Favor Validar          ';
ELSE;                                       
IF (CUERPOART <> CODIGOANT);                
CHAIN (CUERPOART) NGHFFPRART;               
IF %FOUND();                                
*IN31=*ON;                                  
 VALIDAR=1;                                 
 CUERPOTOTA=VALART;                         
 CUERPODES=DESCART;                         
 ARTVEN = CUERPOART;                        
 TOTVEN = VALART;                           
 UPDATE REGVEN;                             
 FECMOD=%DEC(%CHAR(%DATE:*Iso0):8:0);       
 HORAMOD=%DEC(%CHAR(%TIME:*HMS0):6:0);      
 USERMOD=USER;                              
 WDWMSJ1='  El Registro de venta se ha   '; 
 WDWMSJ2='  Actualizado Exitosamente     '; 
  DOW *IN12=*OFF;                           
   EXFMT WDW;                               
  ENDDO;                                    
  *IN12=*OFF;                                
   *IN33=*ON;                                
   *IN32=*ON;                                
   *IN30=*ON;                                
   *IN31=*ON;                                
   *IN34=*ON;                                
   *IN35=*ON;                                
 ELSE;                                       
  CUERPODES=' ';                             
  CUERPOTOTA=*ZEROS;                         
  VALIDAR=0;                                 
  WDWMSJ1='El codigo de Articulo No Existe'; 
  WDWMSJ2='        Favor Validar          '; 
ENDIF;                                       
  ELSE;                                      
   *IN31=*OFF;                               
   VALIDAR=0;                                
   CUERPODES=' ';                            
   CUERPOTOTA=*ZEROS;                        
   WDWMSJ1='El codigo de Articulo Es el    ';
     WDWMSJ2='     Mismo Favor Validar       ';
    ENDIF;                                     
 ENDIF;                                        
 *IN10=*OFF;                                   
OTHER;                                         
  IF CUERPOART=*ZEROS ;                        
   //MOSTRAR MENSAJE DE VACIOS                 
   WDWMSJ1='      Hay Campo Vacios         ';  
   WDWMSJ2='        Favor Validar          ';  
  ELSE;                                        
  CHAIN (CUERPOART) NGHFFPRART;                
  IF %FOUND();                                 
   *IN31=*ON;                                  
   CUERPODES=DESCART;                          
   CUERPOTOTA=VALART;                          
   VALIDAR=1;                                  
   ELSE;                                       
   *IN31=*OFF;                                 
   VALIDAR=0;                                  
   CUERPODES=' ';                              
           CUERPOTOTA=*ZEROS;                         
           WDWMSJ1='El codigo de Articulo No Existe'; 
           WDWMSJ2='        Favor Validar          '; 
         ENDIF;                                       
        ENDIF;                                        
    ENDSL;                                            
    IF VALIDAR=0 AND *IN03=*OFF;                      
     DOW *IN12=*OFF;                                  
      EXFMT WDW;                                      
     ENDDO;                                           
     *IN12=*OFF;                                      
    ENDIF;                                            
   ENDDO;                                             
   *IN03=*OFF;                                        
 /END-FREE                                            
PMODIFICARVENTA...                                    
P                 E                                   

PELIMINARVENTA...                                    
P                 B                                  
DVALIDAR1         S              1B 0 INZ(*ZEROS)    
DVALIDAR2         S              1B 0 INZ(*ZEROS)    
DVALIDAR3         S              1B 0 INZ(*ZEROS)    
 /FREE                                               
    TITULO1= '           BANCOLOMBIA           ';    
    TITULO2= '     ELIMINAR       VENTAS    ';       
    FUNCION='F3=Salir   F10=Confirmar ';             
    WRITE ENCABEZADO;                                
    WRITE TECLAS;                                    
   *IN33=*ON;                                        
   *IN29=*ON;                                        
   *IN32=*ON;                                        
   *IN30=*OFF;                                       
   *IN31=*ON;                                        
   *IN34=*ON;                                        
   *IN35=*ON;                                        
   *in28=*OFF;                                       
    WRITE CUERPO;                                    
   DOW NOT *IN03;                                 
                                                  
   CUERPOIDVE=SBFVENCOD;                          
   CHAIN (SBFVENCOD) NGHFFPRVEN;                  
   CUERPOART=ARTVEN;                              
   CHAIN (ARTVEN) NGHFFPRART;                     
   CUERPODES=DESCART;                             
   CUERPOIDEM=SBFVENIDEM;                         
   CHAIN (CUERPOIDEM) NGHFFPREMP;                 
   CUERPONOME=NOMEMP;                             
   CUERPOFCH=SBFVENFCH;                           
   CUERPOTOTA=SBFVENTOT;                          
   //FALTAN DATOS MODIFICACION                    
   EXFMT CUERPO;                                  
    SELECT;                                       
     WHEN *IN10=*ON;                              
      WDWMSJ1='Esta Seguro Que Desea Eliminar ';  
      WDWMSJ2='      Este Registo? (Y/N)      ';  
        DOW *IN12=*OFF;                           
                                                  
          EXFMT WDW;                                    
          IF WDWOPC='Y' OR WDWOPC='y';                  
           CHAIN (CUERPOIDVE) NGHFFPRVEN;               
           DELETE REGVEN;                               
           WDWMSJ1='  El Registro Se Ha Eliminado  ';   
           WDWMSJ2='       De Manera Exitosa !     ';   
           *IN28=*ON;                                   
           DOW *IN12=*OFF;                              
            EXFMT WDW;                                  
           ENDDO;                                       
           *IN12=*ON;                                   
           *IN03=*ON;                                   
           ELSE;                                        
            *IN12=*ON;                                  
          ENDIF;                                        
         ENDDO;                                         
          *IN12=*OFF;                                   
     ENDSL;                                             
   ENDDO;                                               
   *IN03=*OFF;      
 /END-FREE          
PELIMINARVENTA...   
P                 E 

***********************************************************************************************************************************************************************
***********************************************************************************************************************************************************************
* DEF. DIRECTIVAS DE COMPILACIÓN                             
 Ctl-Opt DatFmt(*ISO) DatEdit(*YMD) FixNbr(*Zoned)           
         Option(*NoDebugIO:*SrcStmt) AlwNull(*UsrCtl)        
         DFTACTGRP(*NO) ActGrp(*Caller);                     
                                                             

// Definición de Constantes globales del programa.     
Dcl-C Q Const('''');                                   
Dcl-C Digitos Const('0123456789.');                    
Dcl-C Ok Const(0);                                     
Dcl-S DTAQ Char(10);                                   
Dcl-S Lib  Char(10);                                   
Dcl-S Long Packed(5:0);                                

// Estructura que contiene la definición de DATA ELEMEN
Dcl-Ds DataElement Qualified;                          
  Existe Char(1);                                      
  NombreDE Char(15);                                   
  TipoDE Char(1);                                      
  FormatoDE Char(1);                                   
  LongDE Zoned(4:0);                                   
  NUmDigitosDE Zoned(1:0);                             
  PosInicialDE Zoned(4:0);                             
  NumDecimalDE ZONED(1:0);                             
End-Ds;                                                

// Estructura con los campos del CABFFMARCA   
Dcl-Ds MARCARTRJ Qualified;                   
   CABMARCA LikeDs(Ds_BINTrj);                
End-Ds;                                       
                                              


 // Estructura para dividir la carga util de Salida. 
 Dcl-Ds Carga_Util_Out;                              
   TrCodErr Char(4) Inz(*Zeros);                     
   TrDesErr Char(50) Inz(*Blanks);                   
 End-Ds;                                             

EncDesRes = %Trim(W_DesRes); 

If Vector.InfoDataElement(i).TipoDE = 'A' Or             
   Vector.InfoDataElement(i).FormatoDE = 'V';            
 Info(i) = %Subst(W_TramaIso:                            
                  Vector.InfoDataElement(i).PosInicialDE:
                  Vector.InfoDataElement(i).LongDE);     

If %Trim(Info(i))= *Blanks Or           
   %Check(Digitos:%Trim(Info(i))) <> 0; 
   Info(i)= *Zeros;                     
Endif;                                  


TimeEmpl = %Diff(%TimeStamp():%TimeStamp(W_TimeStamp:*Iso0):*MS);


// Declarar Cursor                               
 Exec Sql Declare Cur_TRNISO Cursor For Query;   
 Exec Sql Prepare Query From :W_ScripSql;        
// Apertura del Cursor                           
   Exec Sql Open Cur_TRNISO;                     
// Lectura primer registro del Cursor            
   Exec Sql Fetch Cur_TRNISO Into:Ds_COMFFLGISO; 
   DoW SQLCOD = Ok;                              

   Exec Sql Fetch Cur_TRNISO Into:Ds_COMFFLGISO;    
EndDo;                                              
If SQLCOD <> OK;                                    
   W_CodRes='0001';                                 
EndIf;                                              
Exec Sql Close Cur_TRNISO;                          
