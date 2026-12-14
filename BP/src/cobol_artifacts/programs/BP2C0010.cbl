       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BP2C0010.                                            00000020
      *===============================================================  00000030
      *Lanzar OPS: validar, reservar referencia e impactar              00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BPGTOPS END-EXEC.                               00000120
       EXEC SQL INCLUDE BPTCOPS END-EXEC.                               00000130
       01 WS-LEN PIC S9(4) COMP.                                        00000140
       01 WS-RESP PIC S9(9) COMP.                                       00000150
       01 WS-PGM PIC X(8).                                              00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0200.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO OP-RESULT                                   00000210
           MOVE LENGTH OF DFHCOMMAREA TO WS-LEN                         00000220
           EXEC CICS LINK PROGRAM('BL2C0010')                           00000230
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LEN)                       00000240
             RESP(WS-RESP) END-EXEC                                     00000250
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000260
               MOVE 'AC0006' TO OP-RESULT                               00000270
           END-IF                                                       00000280
           IF OP-RESULT NOT = '000000' GOBACK END-IF                    00000290
           MOVE LENGTH OF DFHCOMMAREA TO WS-LEN                         00000300
           EXEC CICS LINK PROGRAM('BQ2C0010')                           00000310
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LEN)                       00000320
             RESP(WS-RESP) END-EXEC                                     00000330
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000340
               MOVE 'AC0006' TO OP-RESULT                               00000350
           END-IF                                                       00000360
           IF OP-RESULT NOT = '000000' GOBACK END-IF                    00000370
           EXEC SQL                                                     00000380
             INSERT INTO SYNTH.BP_OPERATION VALUES                      00000390
             (:OP-REF,:OP-ACCOUNT,:OP-TARGET,:OP-CODE,                  00000400
             :OP-CURRENCY,:OP-AMOUNT,'P',CURRENT DATE)                  00000410
           END-EXEC                                                     00000420
           IF SQLCODE NOT = ZERO                                        00000430
               MOVE 'BP0001' TO OP-RESULT                               00000440
               GOBACK                                                   00000450
           END-IF                                                       00000460
           MOVE LENGTH OF DFHCOMMAREA TO WS-LEN                         00000470
           MOVE 'BO2C0010' TO WS-PGM                                    00000480
           EXEC CICS LINK PROGRAM(WS-PGM)                               00000490
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LEN)                       00000500
             RESP(WS-RESP) END-EXEC                                     00000510
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000520
               MOVE 'AC0006' TO OP-RESULT                               00000530
           END-IF                                                       00000540
           IF OP-RESULT NOT = '000000' GOBACK END-IF                    00000550
           EXEC SQL                                                     00000560
             UPDATE SYNTH.BP_OPERATION SET STATE='C'                    00000570
             WHERE REF_ID=:OP-REF AND STATE='P'                         00000580
           END-EXEC                                                     00000590
           IF SQLCODE NOT = ZERO                                        00000600
               MOVE 'BP0002' TO OP-RESULT                               00000610
               GOBACK                                                   00000620
           END-IF                                                       00000630
           GOBACK.                                                      00000640
