       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG1C0510.                                            00000020
      *===============================================================  00000030
      *Frontera de alta ampliada: UOW y error controlado                00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       01 WS-LEN PIC S9(4) COMP.                                        00000110
       01 WS-RESP PIC S9(9) COMP.                                       00000120
       01 WS-PGM PIC X(8).                                              00000130
       01 WS-OP.                                                        00000140
          COPY ARNC0200.                                                00000150
       LINKAGE SECTION.                                                 00000160
       01 DFHCOMMAREA.                                                  00000170
          COPY ACNC001.                                                 00000180
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000190
           MOVE LENGTH OF DFHCOMMAREA TO WS-LEN                         00000200
           EXEC CICS LINK PROGRAM('BG2C0510')                           00000210
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LEN)                       00000220
             RESP(WS-RESP) END-EXEC                                     00000230
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000240
               MOVE 'AC0006' TO CX-RESULT                               00000250
           END-IF                                                       00000260
           IF CX-RESULT = '000000'                                      00000270
               EXEC CICS SYNCPOINT RESP(WS-RESP) END-EXEC               00000280
               IF WS-RESP NOT = DFHRESP(NORMAL)                         00000290
                   MOVE 'AC0006' TO CX-RESULT                           00000300
               END-IF                                                   00000310
           ELSE                                                         00000320
               EXEC CICS SYNCPOINT ROLLBACK END-EXEC                    00000330
           INITIALIZE WS-OP                                             00000340
           MOVE CX-OP TO OP-ORIGIN                                      00000350
           MOVE CX-USER TO OP-USER                                      00000360
           MOVE CX-BRANCH TO OP-BRANCH                                  00000370
           MOVE CX-ACCOUNT TO OP-ACCOUNT                                00000380
           MOVE CX-CUSTOMER TO OP-CUSTOMER                              00000390
           MOVE CX-PRODUCT TO OP-PRODUCT                                00000400
           MOVE CX-CURRENCY TO OP-CURRENCY                              00000410
           MOVE CX-REF TO OP-REF                                        00000420
               MOVE CX-RESULT TO OP-RESULT                              00000430
               MOVE 'BG2C0510' TO OP-USER                               00000440
           MOVE LENGTH OF WS-OP TO WS-LEN                               00000450
           EXEC CICS LINK PROGRAM('AR2C0999')                           00000460
             COMMAREA(WS-OP) LENGTH(WS-LEN)                             00000470
             RESP(WS-RESP) END-EXEC                                     00000480
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000490
               MOVE 'AC0006' TO OP-RESULT                               00000500
           END-IF                                                       00000510
               IF OP-RESULT = '000000'                                  00000520
                   EXEC CICS SYNCPOINT END-EXEC                         00000530
               ELSE                                                     00000540
                   EXEC CICS SYNCPOINT ROLLBACK END-EXEC                00000550
               END-IF                                                   00000560
           END-IF.                                                      00000570
           GOBACK.                                                      00000580
