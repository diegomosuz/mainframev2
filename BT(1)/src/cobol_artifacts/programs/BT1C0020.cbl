       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BT1C0020.                                            00000020
      *===============================================================  00000030
      *Orden telefonica: usa lanzador OPS como frontera                 00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       01 WS-LEN PIC S9(4) COMP.                                        00000110
       01 WS-RESP PIC S9(9) COMP.                                       00000120
       01 WS-PGM PIC X(8).                                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0200.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE LENGTH OF DFHCOMMAREA TO WS-LEN                         00000180
           EXEC CICS LINK PROGRAM('BP1C0010')                           00000190
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LEN)                       00000200
             RESP(WS-RESP) END-EXEC                                     00000210
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000220
               MOVE 'AC0006' TO OP-RESULT                               00000230
           END-IF                                                       00000240
           GOBACK.                                                      00000250
