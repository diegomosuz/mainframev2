       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG4C0010.
      *Libera retenciones anteriores al día hábil actual; actualiza
      *suma retenida y estado en una sola transacción. Ventana batch
      *exclusiva.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       01 WS-COUNT PIC S9(9) COMP-5.
       01 WS-NET PIC S9(13)V99 COMP-3.
       PROCEDURE DIVISION.
           MOVE ZERO TO RETURN-CODE.
           EXEC SQL
             UPDATE SYNTH.BG_ACCOUNT AS A SET HELD=HELD-( SELECT SUM(
           H.AMOUNT)  FROM SYNTH.BG_HOLD H WHERE
           H.ACCOUNT_ID=A.ACCOUNT_ID AND H.STATE='A' AND
           H.EXPIRY<CURRENT DATE) , UPDATE_DATE=CURRENT DATE WHERE
           EXISTS ( SELECT 1 FROM SYNTH.BG_HOLD H WHERE
           H.ACCOUNT_ID=A.ACCOUNT_ID AND H.STATE='A' AND
           H.EXPIRY<CURRENT DATE)
           END-EXEC.
           IF SQLCODE NOT = ZERO AND SQLCODE NOT = 100
               DISPLAY "SQLCODE=" SQLCODE
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
               GOBACK
           END-IF.
           EXEC SQL
             UPDATE SYNTH.BG_HOLD SET STATE='R' WHERE STATE='A' AND
           EXPIRY<CURRENT DATE
           END-EXEC.
           IF SQLCODE NOT = ZERO AND SQLCODE NOT = 100
               DISPLAY "SQLCODE=" SQLCODE
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
               GOBACK
           END-IF.
           EXEC SQL COMMIT END-EXEC.
           IF SQLCODE NOT = ZERO
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
           END-IF.
           GOBACK.
