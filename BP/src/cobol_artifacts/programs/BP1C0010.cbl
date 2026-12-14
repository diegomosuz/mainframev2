       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BP1C0010.                                            00000020
      *===============================================================  00000030
      *Frontera OPS: confirmar o revertir y abrir incidencia            00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       01 WS-LEN PIC S9(4) COMP.                                        00000110
       01 WS-RESP PIC S9(9) COMP.                                       00000120
       01 WS-PGM PIC X(8).                                              00000130
       01 WS-ERROR PIC X(6).                                            00000140
       LINKAGE SECTION.                                                 00000150
       01 DFHCOMMAREA.                                                  00000160
          COPY ARNC0200.                                                00000170
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000180
           MOVE LENGTH OF DFHCOMMAREA TO WS-LEN                         00000190
           EXEC CICS LINK PROGRAM('BP2C0010')                           00000200
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LEN)                       00000210
             RESP(WS-RESP) END-EXEC                                     00000220
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000230
               MOVE 'AC0006' TO OP-RESULT                               00000240
           END-IF                                                       00000250
           IF OP-RESULT = '000000'                                      00000260
               EXEC CICS SYNCPOINT RESP(WS-RESP) END-EXEC               00000270
               IF WS-RESP NOT = DFHRESP(NORMAL)                         00000280
                   MOVE 'BP0003' TO OP-RESULT                           00000290
               END-IF                                                   00000300
           ELSE                                                         00000310
               MOVE OP-RESULT TO WS-ERROR                               00000320
               EXEC CICS SYNCPOINT ROLLBACK END-EXEC                    00000330
               MOVE 'A' TO OP-ACTION                                    00000340
           MOVE LENGTH OF DFHCOMMAREA TO WS-LEN                         00000350
           EXEC CICS LINK PROGRAM('BX2C0010')                           00000360
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LEN)                       00000370
             RESP(WS-RESP) END-EXEC                                     00000380
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000390
               MOVE 'AC0006' TO OP-RESULT                               00000400
           END-IF                                                       00000410
               IF OP-RESULT = '000000'                                  00000420
                   EXEC CICS SYNCPOINT END-EXEC                         00000430
               ELSE                                                     00000440
                   EXEC CICS SYNCPOINT ROLLBACK END-EXEC                00000450
               END-IF                                                   00000460
               MOVE WS-ERROR TO OP-RESULT                               00000470
           END-IF.                                                      00000480
           GOBACK.                                                      00000490
