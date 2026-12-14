       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG2C0510.                                            00000020
      *===============================================================  00000030
      *Alta ampliada y activacion de cuenta - caso sintetico            00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE QGGTCCT END-EXEC.                               00000120
       EXEC SQL INCLUDE QGTCCCT END-EXEC.                               00000130
       EXEC SQL INCLUDE BGGTGRC END-EXEC.                               00000140
       EXEC SQL INCLUDE BGTCGRC END-EXEC.                               00000150
       01 WS-LEN PIC S9(4) COMP.                                        00000160
       01 WS-RESP PIC S9(9) COMP.                                       00000170
       01 WS-PGM PIC X(8).                                              00000180
       01 WS-OP.                                                        00000190
          COPY ARNC0200.                                                00000200
       01 WS-SEGMENT PIC X(6).                                          00000210
       LINKAGE SECTION.                                                 00000220
       01 DFHCOMMAREA.                                                  00000230
          COPY ACNC001.                                                 00000240
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000250
           MOVE '000000' TO CX-RESULT                                   00000260
           INITIALIZE WS-OP                                             00000270
           MOVE CX-OP TO OP-ORIGIN                                      00000280
           MOVE CX-USER TO OP-USER                                      00000290
           MOVE CX-BRANCH TO OP-BRANCH                                  00000300
           MOVE CX-ACCOUNT TO OP-ACCOUNT                                00000310
           MOVE CX-CUSTOMER TO OP-CUSTOMER                              00000320
           MOVE CX-PRODUCT TO OP-PRODUCT                                00000330
           MOVE CX-CURRENCY TO OP-CURRENCY                              00000340
           MOVE CX-REF TO OP-REF                                        00000350
           MOVE '0563' TO OP-TABLE                                      00000360
           MOVE CX-OP TO OP-CODE                                        00000370
           MOVE LENGTH OF WS-OP TO WS-LEN                               00000380
           EXEC CICS LINK PROGRAM('TC2C0010')                           00000390
             COMMAREA(WS-OP) LENGTH(WS-LEN)                             00000400
             RESP(WS-RESP) END-EXEC                                     00000410
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000420
               MOVE 'AC0006' TO OP-RESULT                               00000430
           END-IF                                                       00000440
           IF OP-RESULT NOT = '000000'                                  00000450
               MOVE OP-RESULT TO CX-RESULT                              00000460
               GOBACK                                                   00000470
           END-IF                                                       00000480
           IF OP-VALUE NOT = 'HABILITADO'                               00000490
               MOVE 'TC0003' TO CX-RESULT                               00000500
               GOBACK                                                   00000510
           END-IF                                                       00000520
           MOVE '0219' TO OP-TABLE                                      00000530
           MOVE CX-PRODUCT TO OP-CODE                                   00000540
           MOVE LENGTH OF WS-OP TO WS-LEN                               00000550
           EXEC CICS LINK PROGRAM('TC2C0010')                           00000560
             COMMAREA(WS-OP) LENGTH(WS-LEN)                             00000570
             RESP(WS-RESP) END-EXEC                                     00000580
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000590
               MOVE 'AC0006' TO OP-RESULT                               00000600
           END-IF                                                       00000610
           IF OP-RESULT NOT = '000000'                                  00000620
               MOVE OP-RESULT TO CX-RESULT                              00000630
               GOBACK                                                   00000640
           END-IF                                                       00000650
           IF OP-VALUE NOT = 'PERMITIDO'                                00000660
               MOVE 'TC0003' TO CX-RESULT                               00000670
               GOBACK                                                   00000680
           END-IF                                                       00000690
           EXEC SQL                                                     00000700
             SELECT SEGMENT INTO :WS-SEGMENT FROM SYNTH.QGDTCCT         00000710
             WHERE CUSTOMER_ID=:CX-CUSTOMER AND STATE='A'               00000720
           END-EXEC                                                     00000730
           IF SQLCODE NOT = ZERO                                        00000740
               MOVE 'BG0051' TO CX-RESULT                               00000750
               GOBACK                                                   00000760
           END-IF                                                       00000770
           MOVE LENGTH OF DFHCOMMAREA TO WS-LEN                         00000780
           EXEC CICS LINK PROGRAM('BG2C0010')                           00000790
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LEN)                       00000800
             RESP(WS-RESP) END-EXEC                                     00000810
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000820
               MOVE 'AC0006' TO CX-RESULT                               00000830
           END-IF                                                       00000840
           IF CX-RESULT NOT = '000000' GOBACK END-IF                    00000850
           EXEC SQL                                                     00000860
             INSERT INTO SYNTH.BGDTGRC VALUES                           00000870
             (:CX-ACCOUNT,:CX-CUSTOMER,:WS-SEGMENT,'A',                 00000880
             CURRENT DATE)                                              00000890
           END-EXEC                                                     00000900
           IF SQLCODE NOT = ZERO                                        00000910
               MOVE 'BG0052' TO CX-RESULT                               00000920
               GOBACK                                                   00000930
           END-IF                                                       00000940
           IF CX-KIND = 'P'                                             00000950
               MOVE 'A' TO OP-ACTION                                    00000960
               MOVE 'PK0001' TO OP-CODE                                 00000970
           MOVE LENGTH OF WS-OP TO WS-LEN                               00000980
           EXEC CICS LINK PROGRAM('PQ2C0010')                           00000990
             COMMAREA(WS-OP) LENGTH(WS-LEN)                             00001000
             RESP(WS-RESP) END-EXEC                                     00001010
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00001020
               MOVE 'AC0006' TO OP-RESULT                               00001030
           END-IF                                                       00001040
           IF OP-RESULT NOT = '000000'                                  00001050
               MOVE OP-RESULT TO CX-RESULT                              00001060
               GOBACK                                                   00001070
           END-IF                                                       00001080
           END-IF                                                       00001090
           MOVE 'A' TO OP-ACTION                                        00001100
           MOVE 'ALTA' TO OP-CODE                                       00001110
           MOVE LENGTH OF WS-OP TO WS-LEN                               00001120
           EXEC CICS LINK PROGRAM('YY2C0010')                           00001130
             COMMAREA(WS-OP) LENGTH(WS-LEN)                             00001140
             RESP(WS-RESP) END-EXEC                                     00001150
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00001160
               MOVE 'AC0006' TO OP-RESULT                               00001170
           END-IF                                                       00001180
           IF OP-RESULT NOT = '000000'                                  00001190
               MOVE OP-RESULT TO CX-RESULT                              00001200
               GOBACK                                                   00001210
           END-IF                                                       00001220
           MOVE 'C' TO OP-ACTION                                        00001230
           MOVE LENGTH OF WS-OP TO WS-LEN                               00001240
           EXEC CICS LINK PROGRAM('YY2C0010')                           00001250
             COMMAREA(WS-OP) LENGTH(WS-LEN)                             00001260
             RESP(WS-RESP) END-EXEC                                     00001270
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00001280
               MOVE 'AC0006' TO OP-RESULT                               00001290
           END-IF                                                       00001300
           IF OP-RESULT NOT = '000000'                                  00001310
               MOVE OP-RESULT TO CX-RESULT                              00001320
               GOBACK                                                   00001330
           END-IF                                                       00001340
           GOBACK.                                                      00001350
