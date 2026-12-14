       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BE2C0010.                                            00000020
      *===============================================================  00000030
      *Liquidar compra de titulos con debito en cuenta                  00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BEGTPOS END-EXEC.                               00000120
       EXEC SQL INCLUDE BETCPOS END-EXEC.                               00000130
       01 WS-LEN PIC S9(4) COMP.                                        00000140
       01 WS-RESP PIC S9(9) COMP.                                       00000150
       01 WS-PGM PIC X(8).                                              00000160
       01 WS-CX.                                                        00000170
          COPY ACNC001.                                                 00000180
       LINKAGE SECTION.                                                 00000190
       01 DFHCOMMAREA.                                                  00000200
          COPY ARNC0200.                                                00000210
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000220
           MOVE '000000' TO OP-RESULT                                   00000230
           INITIALIZE WS-CX                                             00000240
           MOVE '01' TO CX-VERSION                                      00000250
           MOVE OP-ORIGIN TO CX-OP                                      00000260
           MOVE OP-USER TO CX-USER                                      00000270
           MOVE OP-BRANCH TO CX-BRANCH                                  00000280
           MOVE OP-ACCOUNT TO CX-ACCOUNT                                00000290
           MOVE OP-TARGET TO CX-TARGET                                  00000300
           MOVE OP-CUSTOMER TO CX-CUSTOMER                              00000310
           MOVE OP-PRODUCT TO CX-PRODUCT                                00000320
           MOVE OP-CURRENCY TO CX-CURRENCY                              00000330
           MOVE OP-REF TO CX-REF                                        00000340
           MOVE OP-AMOUNT TO CX-AMOUNT                                  00000350
           MOVE LENGTH OF WS-CX TO WS-LEN                               00000360
           EXEC CICS LINK PROGRAM('BG2C0150')                           00000370
             COMMAREA(WS-CX) LENGTH(WS-LEN)                             00000380
             RESP(WS-RESP) END-EXEC                                     00000390
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000400
               MOVE 'AC0006' TO CX-RESULT                               00000410
           END-IF                                                       00000420
           MOVE CX-RESULT TO OP-RESULT                                  00000430
           IF OP-RESULT NOT = '000000' GOBACK END-IF                    00000440
           EXEC SQL                                                     00000450
             INSERT INTO SYNTH.BE_POSITION                              00000460
             VALUES (:OP-ACCOUNT,:OP-CODE,:OP-AMOUNT,'A')               00000470
           END-EXEC                                                     00000480
           IF SQLCODE NOT = ZERO                                        00000490
               MOVE 'BE0001' TO OP-RESULT                               00000500
               GOBACK                                                   00000510
           END-IF                                                       00000520
           GOBACK.                                                      00000530
