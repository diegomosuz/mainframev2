       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. PQ2C0010.                                            00000020
      *===============================================================  00000030
      *Elegibilidad y vinculacion de paquete de productos               00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE PQGTPAQ END-EXEC.                               00000120
       EXEC SQL INCLUDE PQTCPAQ END-EXEC.                               00000130
       EXEC SQL INCLUDE PQGTMEM END-EXEC.                               00000140
       EXEC SQL INCLUDE PQTCMEM END-EXEC.                               00000150
       01 WS-RATE PIC S9(3)V9(4) COMP-3.                                00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0200.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO OP-RESULT                                   00000210
           EVALUATE OP-ACTION                                           00000220
             WHEN 'A'                                                   00000230
           EXEC SQL                                                     00000240
             SELECT DISCOUNT INTO :WS-RATE FROM SYNTH.PQ_PACKAGE        00000250
             WHERE PACKAGE_ID=:OP-CODE AND PRODUCT_ID=:OP-PRODUCT       00000260
             AND STATE='A'                                              00000270
           END-EXEC                                                     00000280
           EVALUATE SQLCODE                                             00000290
             WHEN ZERO CONTINUE                                         00000300
             WHEN 100                                                   00000310
               MOVE 'PQ0001' TO OP-RESULT                               00000320
               GOBACK                                                   00000330
             WHEN OTHER                                                 00000340
               MOVE 'PQ0002' TO OP-RESULT                               00000350
               GOBACK                                                   00000360
           END-EVALUATE                                                 00000370
           EXEC SQL                                                     00000380
             INSERT INTO SYNTH.PQ_MEMBER                                00000390
             VALUES (:OP-ACCOUNT,:OP-CODE,'A',CURRENT DATE)             00000400
           END-EXEC                                                     00000410
           IF SQLCODE NOT = ZERO                                        00000420
               MOVE 'PQ0002' TO OP-RESULT                               00000430
               GOBACK                                                   00000440
           END-IF                                                       00000450
             WHEN 'B'                                                   00000460
           EXEC SQL                                                     00000470
             UPDATE SYNTH.PQ_MEMBER SET STATE='I'                       00000480
             WHERE ACCOUNT_ID=:OP-ACCOUNT AND PACKAGE_ID=:OP-CODE       00000490
             AND STATE='A'                                              00000500
           END-EXEC                                                     00000510
           IF SQLCODE NOT = ZERO                                        00000520
               MOVE 'PQ0002' TO OP-RESULT                               00000530
               GOBACK                                                   00000540
           END-IF                                                       00000550
             WHEN OTHER                                                 00000560
               MOVE 'PQ0003' TO OP-RESULT                               00000570
           END-EVALUATE.                                                00000580
           GOBACK.                                                      00000590
