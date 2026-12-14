       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BP4C0010.                                            00000020
      *===============================================================  00000030
      *Cargar OPS validadas como pendientes para lanzamiento            00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       INPUT-OUTPUT SECTION.                                            00000090
       FILE-CONTROL.                                                    00000100
           SELECT OPSIN ASSIGN TO OPSIN                                 00000110
             ORGANIZATION IS SEQUENTIAL.                                00000120
       DATA DIVISION.                                                   00000130
       FILE SECTION.                                                    00000140
       FD OPSIN RECORDING MODE F.                                       00000150
       01 OPS-IN-REC.                                                   00000160
          COPY BGNCOP01.                                                00000170
       WORKING-STORAGE SECTION.                                         00000180
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000190
       EXEC SQL INCLUDE BPGTOPS END-EXEC.                               00000200
       EXEC SQL INCLUDE BPTCOPS END-EXEC.                               00000210
       01 WS-END PIC X VALUE SPACE.                                     00000220
       01 WS-AMOUNT PIC S9(13)V99 COMP-3.                               00000230
       PROCEDURE DIVISION.                                              00000240
           MOVE ZERO TO RETURN-CODE                                     00000250
           OPEN INPUT OPSIN                                             00000260
           PERFORM UNTIL WS-END = 'S'                                   00000270
               READ OPSIN AT END MOVE 'S' TO WS-END                     00000280
               NOT AT END PERFORM 1000-CARGA END-READ                   00000290
           END-PERFORM                                                  00000300
           CLOSE OPSIN.                                                 00000310
           GOBACK.                                                      00000320
       1000-CARGA.                                                      00000330
           MOVE FR-AMOUNT TO WS-AMOUNT                                  00000340
           EXEC SQL                                                     00000350
             INSERT INTO SYNTH.BP_OPERATION VALUES                      00000360
             (:FR-REF,:FR-ACCOUNT,:FR-TARGET,:FR-CODE,                  00000370
             :FR-CURRENCY,:WS-AMOUNT,'P',CURRENT DATE)                  00000380
           END-EXEC                                                     00000390
           EVALUATE SQLCODE                                             00000400
             WHEN ZERO                                                  00000410
               EXEC SQL COMMIT END-EXEC                                 00000420
               IF SQLCODE NOT = ZERO                                    00000430
                   MOVE 12 TO RETURN-CODE                               00000440
                   EXEC SQL ROLLBACK END-EXEC                           00000450
                   MOVE 'S' TO WS-END                                   00000460
               END-IF                                                   00000470
             WHEN -803                                                  00000480
               EXEC SQL ROLLBACK END-EXEC                               00000490
               IF RETURN-CODE < 4 MOVE 4 TO RETURN-CODE END-IF          00000500
             WHEN OTHER                                                 00000510
               EXEC SQL ROLLBACK END-EXEC                               00000520
               MOVE 12 TO RETURN-CODE                                   00000530
               MOVE 'S' TO WS-END                                       00000540
           END-EVALUATE.                                                00000550
