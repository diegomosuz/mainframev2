       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BO4C0010.                                            00000020
      *===============================================================  00000030
      *Impactacion batch de traspasos pendientes con partida doble      00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BPGTOPS END-EXEC.                               00000120
       EXEC SQL INCLUDE BPTCOPS END-EXEC.                               00000130
       EXEC SQL INCLUDE BGGTVTP END-EXEC.                               00000140
       EXEC SQL INCLUDE BGTCVTP END-EXEC.                               00000150
       01 WS-END PIC X VALUE SPACE.                                     00000160
       01 WS-OP.                                                        00000170
          COPY ARNC0200.                                                00000180
       EXEC SQL DECLARE C-OPS CURSOR WITH HOLD FOR                      00000190
        SELECT REF_ID,ACCOUNT_ID,TARGET_ID,CURRENCY,AMOUNT              00000200
        FROM SYNTH.BP_OPERATION WHERE STATE='P'                         00000210
        AND CODE='TRASPA' ORDER BY REF_ID END-EXEC.                     00000220
       PROCEDURE DIVISION.                                              00000230
           MOVE ZERO TO RETURN-CODE                                     00000240
           EXEC SQL OPEN C-OPS END-EXEC                                 00000250
           IF SQLCODE NOT = ZERO MOVE 12 TO RETURN-CODE                 00000260
               GOBACK END-IF                                            00000270
           PERFORM UNTIL WS-END = 'S'                                   00000280
               EXEC SQL FETCH C-OPS INTO :OP-REF,:OP-ACCOUNT,           00000290
                 :OP-TARGET,:OP-CURRENCY,:OP-AMOUNT END-EXEC            00000300
               EVALUATE SQLCODE                                         00000310
                 WHEN ZERO PERFORM 1000-IMPACTA                         00000320
                 WHEN 100 MOVE 'S' TO WS-END                            00000330
                 WHEN OTHER MOVE 12 TO RETURN-CODE                      00000340
                   MOVE 'S' TO WS-END                                   00000350
               END-EVALUATE                                             00000360
           END-PERFORM                                                  00000370
           EXEC SQL CLOSE C-OPS END-EXEC.                               00000380
           GOBACK.                                                      00000390
       1000-IMPACTA.                                                    00000400
           IF OP-ACCOUNT = OP-TARGET OR OP-AMOUNT <= ZERO               00000410
               PERFORM 9000-ERROR EXIT PARAGRAPH                        00000420
           END-IF                                                       00000430
           EXEC SQL                                                     00000440
             UPDATE SYNTH.BP_OPERATION SET STATE='R'                    00000450
             WHERE REF_ID=:OP-REF AND STATE='P'                         00000460
           END-EXEC                                                     00000470
           IF SQLCODE NOT = ZERO OR SQLERRD(3) NOT = 1                  00000480
               PERFORM 9000-ERROR EXIT PARAGRAPH END-IF                 00000490
           EXEC SQL                                                     00000500
             UPDATE SYNTH.BG_ACCOUNT SET BALANCE=BALANCE-:OP-AMOUNT,    00000510
             UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:OP-ACCOUNT      00000520
             AND STATE='A' AND CURRENCY=:OP-CURRENCY                    00000530
             AND BALANCE-HELD+OD_LIMIT >= :OP-AMOUNT                    00000540
             AND NOT EXISTS (SELECT 1 FROM SYNTH.BQ_NOTICE N            00000550
             WHERE N.ACCOUNT_ID=:OP-ACCOUNT AND N.STATE='A'             00000560
             AND N.EXPIRY>=CURRENT DATE AND N.KIND IN ('B','C'))        00000570
           END-EXEC                                                     00000580
           IF SQLCODE NOT = ZERO OR SQLERRD(3) NOT = 1                  00000590
               PERFORM 9000-ERROR EXIT PARAGRAPH END-IF                 00000600
           EXEC SQL                                                     00000610
             UPDATE SYNTH.BG_ACCOUNT SET BALANCE=BALANCE+:OP-AMOUNT,    00000620
             UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:OP-TARGET       00000630
             AND STATE='A' AND CURRENCY=:OP-CURRENCY                    00000640
           END-EXEC                                                     00000650
           IF SQLCODE NOT = ZERO OR SQLERRD(3) NOT = 1                  00000660
               PERFORM 9000-ERROR EXIT PARAGRAPH END-IF                 00000670
           EXEC SQL                                                     00000680
             INSERT INTO SYNTH.BG_MOVEMENT VALUES                       00000690
             (:OP-REF,:OP-ACCOUNT,'D',:OP-AMOUNT,:OP-CURRENCY,          00000700
             CURRENT DATE,:OP-REF),                                     00000710
             (:OP-REF,:OP-TARGET,'C',:OP-AMOUNT,:OP-CURRENCY,           00000720
             CURRENT DATE,:OP-REF)                                      00000730
           END-EXEC                                                     00000740
           IF SQLCODE NOT = ZERO                                        00000750
               PERFORM 9000-ERROR EXIT PARAGRAPH END-IF                 00000760
           EXEC SQL                                                     00000770
             INSERT INTO SYNTH.BA_ENTRY VALUES                          00000780
             (:OP-REF,:OP-ACCOUNT,'D','1','DEPOSITS',                   00000790
             :OP-CURRENCY,:OP-AMOUNT,CURRENT DATE),                     00000800
             (:OP-REF,:OP-ACCOUNT,'D','2','CLEARING',                   00000810
             :OP-CURRENCY,-:OP-AMOUNT,CURRENT DATE),                    00000820
             (:OP-REF,:OP-TARGET,'C','1','DEPOSITS',                    00000830
             :OP-CURRENCY,-:OP-AMOUNT,CURRENT DATE),                    00000840
             (:OP-REF,:OP-TARGET,'C','2','CLEARING',                    00000850
             :OP-CURRENCY,:OP-AMOUNT,CURRENT DATE)                      00000860
           END-EXEC                                                     00000870
           IF SQLCODE NOT = ZERO                                        00000880
               PERFORM 9000-ERROR EXIT PARAGRAPH END-IF                 00000890
           EXEC SQL                                                     00000900
             UPDATE SYNTH.BP_OPERATION SET STATE='C'                    00000910
             WHERE REF_ID=:OP-REF AND STATE='R'                         00000920
           END-EXEC                                                     00000930
           IF SQLCODE NOT = ZERO OR SQLERRD(3) NOT = 1                  00000940
               PERFORM 9000-ERROR EXIT PARAGRAPH END-IF                 00000950
           EXEC SQL                                                     00000960
             UPDATE SYNTH.BGDTVTP SET STATE='C'                         00000970
             WHERE REF_ID=:OP-REF AND STATE='P'                         00000980
           END-EXEC                                                     00000990
           IF SQLCODE NOT = ZERO OR SQLERRD(3) NOT = 1                  00001000
               PERFORM 9000-ERROR EXIT PARAGRAPH END-IF                 00001010
           EXEC SQL COMMIT END-EXEC                                     00001020
           IF SQLCODE NOT = ZERO PERFORM 9000-ERROR END-IF.             00001030
       9000-ERROR.                                                      00001040
           EXEC SQL ROLLBACK END-EXEC                                   00001050
           MOVE 12 TO RETURN-CODE                                       00001060
           MOVE 'S' TO WS-END.                                          00001070
