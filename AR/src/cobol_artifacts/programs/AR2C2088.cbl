       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AR2C2088.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE ERROR                         00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY ARNC2088.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE ARGTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE ARTCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'AR002088' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000310
           CALL 'AR7C2088' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000330
           MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH                      00000340
           EXEC CICS LINK                                               00000350
             PROGRAM('TC2C0900')                                        00000360
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LENGTH)                    00000370
             RESP(WS-RESP) END-EXEC                                     00000380
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000390
               MOVE 'VP0005' TO VP-RESULT                               00000400
           END-IF                                                       00000410
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000420
           PERFORM 2000-PARAMETRO                                       00000430
           GOBACK.                                                      00000440
       1000-DECISION.                                                   00000450
           EVALUATE VP-SEGMENT                                          00000460
             WHEN 001                                                   00000470
               MOVE 144 TO WS-MIN                                       00000480
               MOVE 36640 TO WS-MAX                                     00000490
               MOVE 0.4616 TO WS-RATE                                   00000500
               IF VP-STATE NOT = 'A'                                    00000510
                   MOVE 'VP0002' TO VP-RESULT                           00000520
               ELSE IF VP-CHANNEL NOT = 'T'                             00000530
                   MOVE 'VP0003' TO VP-RESULT                           00000540
               ELSE IF VP-AMOUNT < WS-MIN                               00000550
                    OR VP-AMOUNT > WS-MAX                               00000560
                   MOVE 'VP0004' TO VP-RESULT                           00000570
               ELSE                                                     00000580
                   MOVE WS-RATE TO VP-RATE                              00000590
               END-IF END-IF END-IF                                     00000600
             WHEN 002                                                   00000610
               MOVE 151 TO WS-MIN                                       00000620
               MOVE 36684 TO WS-MAX                                     00000630
               MOVE 0.4627 TO WS-RATE                                   00000640
               IF VP-STATE NOT = 'A'                                    00000650
                   MOVE 'VP0002' TO VP-RESULT                           00000660
               ELSE IF VP-CHANNEL NOT = 'D'                             00000670
                   MOVE 'VP0003' TO VP-RESULT                           00000680
               ELSE IF VP-AMOUNT < WS-MIN                               00000690
                    OR VP-AMOUNT > WS-MAX                               00000700
                   MOVE 'VP0004' TO VP-RESULT                           00000710
               ELSE                                                     00000720
                   MOVE WS-RATE TO VP-RATE                              00000730
               END-IF END-IF END-IF                                     00000740
             WHEN 003                                                   00000750
               MOVE 158 TO WS-MIN                                       00000760
               MOVE 36728 TO WS-MAX                                     00000770
               MOVE 0.4638 TO WS-RATE                                   00000780
               IF VP-STATE NOT = 'A'                                    00000790
                   MOVE 'VP0002' TO VP-RESULT                           00000800
               ELSE IF VP-CHANNEL NOT = 'S'                             00000810
                   MOVE 'VP0003' TO VP-RESULT                           00000820
               ELSE IF VP-AMOUNT < WS-MIN                               00000830
                    OR VP-AMOUNT > WS-MAX                               00000840
                   MOVE 'VP0004' TO VP-RESULT                           00000850
               ELSE                                                     00000860
                   MOVE WS-RATE TO VP-RATE                              00000870
               END-IF END-IF END-IF                                     00000880
             WHEN 004                                                   00000890
               MOVE 165 TO WS-MIN                                       00000900
               MOVE 36772 TO WS-MAX                                     00000910
               MOVE 0.4649 TO WS-RATE                                   00000920
               IF VP-STATE NOT = 'A'                                    00000930
                   MOVE 'VP0002' TO VP-RESULT                           00000940
               ELSE IF VP-CHANNEL NOT = 'T'                             00000950
                   MOVE 'VP0003' TO VP-RESULT                           00000960
               ELSE IF VP-AMOUNT < WS-MIN                               00000970
                    OR VP-AMOUNT > WS-MAX                               00000980
                   MOVE 'VP0004' TO VP-RESULT                           00000990
               ELSE                                                     00001000
                   MOVE WS-RATE TO VP-RATE                              00001010
               END-IF END-IF END-IF                                     00001020
             WHEN OTHER                                                 00001030
               MOVE 'VP0006' TO VP-RESULT                               00001040
           END-EVALUATE.                                                00001050
       2000-PARAMETRO.                                                  00001060
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00001070
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00001080
             FROM SYNTH.AR_POLICY                                       00001090
             WHERE POLICY_ID = :VP-POLICY                               00001100
               AND SEGMENT = :VP-SEGMENT                                00001110
           END-EXEC                                                     00001120
           EVALUATE SQLCODE                                             00001130
             WHEN ZERO                                                  00001140
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00001150
                   MOVE 'VP0004' TO VP-RESULT                           00001160
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00001170
             WHEN 100                                                   00001180
               MOVE 'VP0006' TO VP-RESULT                               00001190
             WHEN OTHER                                                 00001200
               MOVE 'VP0007' TO VP-RESULT                               00001210
           END-EVALUATE.                                                00001220
