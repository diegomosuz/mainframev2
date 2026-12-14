       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. YY2C0010.                                            00000020
      *===============================================================  00000030
      *Crear, asignar o finalizar tarea de cuentas                      00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE YYGTTAR END-EXEC.                               00000120
       EXEC SQL INCLUDE YYTCTAR END-EXEC.                               00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0200.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO OP-RESULT                                   00000180
           EVALUATE OP-ACTION                                           00000190
             WHEN 'A'                                                   00000200
           EXEC SQL                                                     00000210
             INSERT INTO SYNTH.YY_TASK                                  00000220
             VALUES (:OP-REF,:OP-ACCOUNT,:OP-CODE,'P',                  00000230
             :OP-USER,CURRENT DATE)                                     00000240
           END-EXEC                                                     00000250
           IF SQLCODE NOT = ZERO                                        00000260
               MOVE 'YY0002' TO OP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
             WHEN 'C'                                                   00000300
           EXEC SQL                                                     00000310
             UPDATE SYNTH.YY_TASK SET STATE='C'                         00000320
             WHERE TASK_ID=:OP-REF AND STATE='P'                        00000330
             AND OWNER_ID=:OP-USER                                      00000340
           END-EXEC                                                     00000350
           IF SQLCODE NOT = ZERO                                        00000360
               MOVE 'YY0002' TO OP-RESULT                               00000370
               GOBACK                                                   00000380
           END-IF                                                       00000390
             WHEN 'S'                                                   00000400
           EXEC SQL                                                     00000410
             UPDATE SYNTH.YY_TASK SET OWNER_ID=:OP-USER                 00000420
             WHERE TASK_ID=:OP-REF AND STATE='P'                        00000430
           END-EXEC                                                     00000440
           IF SQLCODE NOT = ZERO                                        00000450
               MOVE 'YY0002' TO OP-RESULT                               00000460
               GOBACK                                                   00000470
           END-IF                                                       00000480
             WHEN OTHER                                                 00000490
               MOVE 'YY0003' TO OP-RESULT                               00000500
           END-EVALUATE.                                                00000510
           GOBACK.                                                      00000520
