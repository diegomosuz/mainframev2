       IDENTIFICATION DIVISION.
       PROGRAM-ID. BA4C0010.
      *Calcula neto diario por moneda, debe ser cero; conserva
      *resultado para auditoría.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       01 WS-COUNT PIC S9(9) COMP-5.
       01 WS-NET PIC S9(13)V99 COMP-3.
       PROCEDURE DIVISION.
           MOVE ZERO TO RETURN-CODE.
           EXEC SQL
             DELETE FROM SYNTH.BA_TRIAL WHERE RUN_DATE=CURRENT DATE
           END-EXEC.
           IF SQLCODE NOT = ZERO AND SQLCODE NOT = 100
               DISPLAY "SQLCODE=" SQLCODE
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
               GOBACK
           END-IF.
           EXEC SQL
             INSERT INTO SYNTH.BA_TRIAL SELECT CURRENT DATE, CURRENCY,
           SUM( AMOUNT)  FROM SYNTH.BA_ENTRY WHERE EVENT_DATE=CURRENT
           DATE GROUP BY CURRENCY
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
