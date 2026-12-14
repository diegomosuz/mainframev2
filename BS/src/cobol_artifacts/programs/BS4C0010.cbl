       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BS4C0010.                                            00000020
      *===============================================================  00000030
      *Calcular exposicion simplificada de sobregiro                    00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BSGTEXP END-EXEC.                               00000120
       EXEC SQL INCLUDE BSTCEXP END-EXEC.                               00000130
       PROCEDURE DIVISION.                                              00000140
           MOVE ZERO TO RETURN-CODE                                     00000150
           EXEC SQL                                                     00000160
             INSERT INTO SYNTH.BS_EXPOSURE                              00000170
             SELECT ACCOUNT_ID, -BALANCE, 1.0000,CURRENT DATE           00000180
             FROM SYNTH.BG_ACCOUNT WHERE BALANCE < 0                    00000190
             AND NOT EXISTS (SELECT 1 FROM SYNTH.BS_EXPOSURE E          00000200
             WHERE E.ACCOUNT_ID=BG_ACCOUNT.ACCOUNT_ID                   00000210
             AND E.ASOF_DATE=CURRENT DATE)                              00000220
           END-EXEC                                                     00000230
           IF SQLCODE NOT = ZERO AND SQLCODE NOT = 100                  00000240
               EXEC SQL ROLLBACK END-EXEC                               00000250
               MOVE 12 TO RETURN-CODE                                   00000260
           ELSE                                                         00000270
               EXEC SQL COMMIT END-EXEC                                 00000280
           END-IF.                                                      00000290
           GOBACK.                                                      00000300
