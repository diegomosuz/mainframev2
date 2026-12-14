       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BO2C0010.                                            00000020
      *===============================================================  00000030
      *Impactar OPS sobre cuentas en UOW del lanzador                   00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       01 WS-LEN PIC S9(4) COMP.                                        00000110
       01 WS-RESP PIC S9(9) COMP.                                       00000120
       01 WS-PGM PIC X(8).                                              00000130
       01 WS-CX.                                                        00000140
          COPY ACNC001.                                                 00000150
       LINKAGE SECTION.                                                 00000160
       01 DFHCOMMAREA.                                                  00000170
          COPY ARNC0200.                                                00000180
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000190
           MOVE '000000' TO OP-RESULT                                   00000200
           INITIALIZE WS-CX                                             00000210
           MOVE '01' TO CX-VERSION                                      00000220
           MOVE OP-ORIGIN TO CX-OP                                      00000230
           MOVE OP-USER TO CX-USER                                      00000240
           MOVE OP-BRANCH TO CX-BRANCH                                  00000250
           MOVE OP-ACCOUNT TO CX-ACCOUNT                                00000260
           MOVE OP-TARGET TO CX-TARGET                                  00000270
           MOVE OP-CUSTOMER TO CX-CUSTOMER                              00000280
           MOVE OP-PRODUCT TO CX-PRODUCT                                00000290
           MOVE OP-CURRENCY TO CX-CURRENCY                              00000300
           MOVE OP-REF TO CX-REF                                        00000310
           MOVE OP-AMOUNT TO CX-AMOUNT                                  00000320
           EVALUATE OP-VALUE(1:1)                                       00000330
             WHEN 'D'                                                   00000340
           MOVE LENGTH OF WS-CX TO WS-LEN                               00000350
           EXEC CICS LINK PROGRAM('BG2C0150')                           00000360
             COMMAREA(WS-CX) LENGTH(WS-LEN)                             00000370
             RESP(WS-RESP) END-EXEC                                     00000380
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000390
               MOVE 'AC0006' TO CX-RESULT                               00000400
           END-IF                                                       00000410
             WHEN 'C'                                                   00000420
           MOVE LENGTH OF WS-CX TO WS-LEN                               00000430
           EXEC CICS LINK PROGRAM('BG2C0160')                           00000440
             COMMAREA(WS-CX) LENGTH(WS-LEN)                             00000450
             RESP(WS-RESP) END-EXEC                                     00000460
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000470
               MOVE 'AC0006' TO CX-RESULT                               00000480
           END-IF                                                       00000490
             WHEN 'T'                                                   00000500
           MOVE LENGTH OF WS-CX TO WS-LEN                               00000510
           EXEC CICS LINK PROGRAM('BG2C0170')                           00000520
             COMMAREA(WS-CX) LENGTH(WS-LEN)                             00000530
             RESP(WS-RESP) END-EXEC                                     00000540
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000550
               MOVE 'AC0006' TO CX-RESULT                               00000560
           END-IF                                                       00000570
             WHEN OTHER                                                 00000580
               MOVE 'BO0001' TO CX-RESULT                               00000590
           END-EVALUATE                                                 00000600
           MOVE CX-RESULT TO OP-RESULT.                                 00000610
           GOBACK.                                                      00000620
