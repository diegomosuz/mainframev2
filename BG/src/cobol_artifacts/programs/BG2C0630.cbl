       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG2C0630.                                            00000020
      *===============================================================  00000030
      *Programar traspaso futuro o cancelar pendiente                   00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BGGTVTP END-EXEC.                               00000120
       EXEC SQL INCLUDE BGTCVTP END-EXEC.                               00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0200.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO OP-RESULT                                   00000180
           EVALUATE OP-ACTION                                           00000190
             WHEN 'A'                                                   00000200
               IF OP-ACCOUNT = OP-TARGET OR OP-AMOUNT <= ZERO           00000210
                   MOVE 'BG0063' TO OP-RESULT GOBACK                    00000220
               END-IF                                                   00000230
           EXEC SQL                                                     00000240
             INSERT INTO SYNTH.BGDTVTP                                  00000250
             VALUES (:OP-REF,:OP-ACCOUNT,:OP-TARGET,:OP-CURRENCY,       00000260
             :OP-AMOUNT,'TRASPA',:OP-DATE,'P')                          00000270
           END-EXEC                                                     00000280
           IF SQLCODE NOT = ZERO                                        00000290
               MOVE 'BG0064' TO OP-RESULT                               00000300
               GOBACK                                                   00000310
           END-IF                                                       00000320
             WHEN 'C'                                                   00000330
           EXEC SQL                                                     00000340
             UPDATE SYNTH.BGDTVTP SET STATE='X'                         00000350
             WHERE REF_ID=:OP-REF AND STATE='P'                         00000360
           END-EXEC                                                     00000370
           IF SQLCODE NOT = ZERO                                        00000380
               MOVE 'BG0064' TO OP-RESULT                               00000390
               GOBACK                                                   00000400
           END-IF                                                       00000410
             WHEN OTHER                                                 00000420
               MOVE 'BG0063' TO OP-RESULT                               00000430
           END-EVALUATE.                                                00000440
           GOBACK.                                                      00000450
