       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BT1C0010.                                            00000020
      *===============================================================  00000030
      *Consulta telefonica de saldo mediante cuentas                    00000040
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
           MOVE LENGTH OF WS-CX TO WS-LEN                               00000330
           EXEC CICS LINK PROGRAM('BG2C0020')                           00000340
             COMMAREA(WS-CX) LENGTH(WS-LEN)                             00000350
             RESP(WS-RESP) END-EXEC                                     00000360
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000370
               MOVE 'AC0006' TO CX-RESULT                               00000380
           END-IF                                                       00000390
           MOVE CX-RESULT TO OP-RESULT                                  00000400
           IF OP-RESULT = '000000'                                      00000410
               MOVE CX-AVAILABLE TO OP-AMOUNT                           00000420
               MOVE CX-STATE TO OP-STATE                                00000430
           END-IF.                                                      00000440
           GOBACK.                                                      00000450
