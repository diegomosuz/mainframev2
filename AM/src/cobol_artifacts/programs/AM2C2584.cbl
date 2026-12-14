       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AM2C2584.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE AUTORIZACION                  00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY AMNC2584.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE AMGTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE AMTCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'AM002584' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000310
           CALL 'AM7C2584' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000330
           PERFORM 2000-PARAMETRO                                       00000340
           GOBACK.                                                      00000350
       1000-DECISION.                                                   00000360
           EVALUATE VP-SEGMENT                                          00000370
             WHEN 001                                                   00000380
               MOVE 592 TO WS-MIN                                       00000390
               MOVE 45520 TO WS-MAX                                     00000400
               MOVE 0.3088 TO WS-RATE                                   00000410
               IF VP-STATE NOT = 'A'                                    00000420
                   MOVE 'VP0002' TO VP-RESULT                           00000430
               ELSE IF VP-CHANNEL NOT = 'D'                             00000440
                   MOVE 'VP0003' TO VP-RESULT                           00000450
               ELSE IF VP-AMOUNT < WS-MIN                               00000460
                    OR VP-AMOUNT > WS-MAX                               00000470
                   MOVE 'VP0004' TO VP-RESULT                           00000480
               ELSE                                                     00000490
                   MOVE WS-RATE TO VP-RATE                              00000500
               END-IF END-IF END-IF                                     00000510
             WHEN OTHER                                                 00000520
               MOVE 'VP0006' TO VP-RESULT                               00000530
           END-EVALUATE.                                                00000540
       2000-PARAMETRO.                                                  00000550
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00000560
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00000570
             FROM SYNTH.AM_POLICY                                       00000580
             WHERE POLICY_ID = :VP-POLICY                               00000590
               AND SEGMENT = :VP-SEGMENT                                00000600
           END-EXEC                                                     00000610
           EVALUATE SQLCODE                                             00000620
             WHEN ZERO                                                  00000630
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00000640
                   MOVE 'VP0004' TO VP-RESULT                           00000650
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00000660
             WHEN 100                                                   00000670
               MOVE 'VP0006' TO VP-RESULT                               00000680
             WHEN OTHER                                                 00000690
               MOVE 'VP0007' TO VP-RESULT                               00000700
           END-EVALUATE.                                                00000710
