       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG4C0020.
      *Inactiva cuentas sin actividad por 365 días y sin retenciones;
      *mantiene fondos.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       01 WS-COUNT PIC S9(9) COMP-5.
       01 WS-NET PIC S9(13)V99 COMP-3.
       PROCEDURE DIVISION.
           MOVE ZERO TO RETURN-CODE.
           EXEC SQL
             UPDATE SYNTH.BG_ACCOUNT SET STATE='D', UPDATE_DATE=CURRENT
           DATE WHERE STATE='A' AND HELD=0 AND UPDATE_DATE<=CURRENT DATE
           - 365 DAYS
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
