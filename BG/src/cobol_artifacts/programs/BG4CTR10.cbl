       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG4CTR10.                                            00000020
      *===============================================================  00000030
      *Generacion de OPS de traspasos por cursor DB2                    00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       INPUT-OUTPUT SECTION.                                            00000090
       FILE-CONTROL.                                                    00000100
           SELECT OPSOUT ASSIGN TO S1DQRAP0                             00000110
             ORGANIZATION IS SEQUENTIAL.                                00000120
       DATA DIVISION.                                                   00000130
       FILE SECTION.                                                    00000140
       FD OPSOUT RECORDING MODE F.                                      00000150
       01 OPS-REC.                                                      00000160
          COPY BGNCOP01.                                                00000170
       WORKING-STORAGE SECTION.                                         00000180
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000190
       EXEC SQL INCLUDE BGGTVTP END-EXEC.                               00000200
       EXEC SQL INCLUDE BGTCVTP END-EXEC.                               00000210
       01 WS-END PIC X VALUE SPACE.                                     00000220
       01 WS-AMOUNT PIC S9(13)V99 COMP-3.                               00000230
       EXEC SQL DECLARE C-TRASP CURSOR FOR                              00000240
        SELECT REF_ID,ACCOUNT_ID,TARGET_ID,CURRENCY,AMOUNT,             00000250
        CODE,VALUE_DATE FROM SYNTH.BGDTVTP                              00000260
        WHERE STATE='P' AND VALUE_DATE <= CURRENT DATE                  00000270
        ORDER BY REF_ID END-EXEC.                                       00000280
       PROCEDURE DIVISION.                                              00000290
           MOVE ZERO TO RETURN-CODE                                     00000300
           OPEN OUTPUT OPSOUT                                           00000310
           EXEC SQL OPEN C-TRASP END-EXEC                               00000320
           IF SQLCODE NOT = ZERO                                        00000330
               MOVE 33 TO RETURN-CODE                                   00000340
           ELSE                                                         00000350
               PERFORM UNTIL WS-END = 'S'                               00000360
                   PERFORM 1000-FETCH                                   00000370
               END-PERFORM                                              00000380
               EXEC SQL CLOSE C-TRASP END-EXEC                          00000390
           END-IF                                                       00000400
           CLOSE OPSOUT.                                                00000410
           GOBACK.                                                      00000420
       1000-FETCH.                                                      00000430
           EXEC SQL FETCH C-TRASP INTO                                  00000440
             :FR-REF,:FR-ACCOUNT,:FR-TARGET,:FR-CURRENCY,               00000450
             :WS-AMOUNT,:FR-CODE,:FR-DATE                               00000460
           END-EXEC                                                     00000470
           EVALUATE SQLCODE                                             00000480
             WHEN ZERO                                                  00000490
               IF WS-AMOUNT > ZERO                                      00000500
                   MOVE WS-AMOUNT TO FR-AMOUNT                          00000510
                   MOVE SPACES TO FR-FILLER                             00000520
                   WRITE OPS-REC                                        00000530
               END-IF                                                   00000540
             WHEN 100                                                   00000550
               MOVE 'S' TO WS-END                                       00000560
             WHEN OTHER                                                 00000570
               MOVE 'S' TO WS-END                                       00000580
               MOVE 33 TO RETURN-CODE                                   00000590
           END-EVALUATE.                                                00000600
