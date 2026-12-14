       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG4C0050.
      *Genera detalle persistente de movimientos para solicitudes
      *pendientes y las completa; período completo hasta ejecución, no
      *envío externo.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       01 WS-COUNT PIC S9(9) COMP-5.
       01 WS-NET PIC S9(13)V99 COMP-3.
       PROCEDURE DIVISION.
           MOVE ZERO TO RETURN-CODE.
           EXEC SQL
             INSERT INTO SYNTH.BG_STMT_LINE SELECT S.REF_ID, M.REF_ID,
           M.ACCOUNT_ID, M.KIND, M.AMOUNT, M.EVENT_DATE FROM
           SYNTH.BG_STATEMENT S JOIN SYNTH.BG_MOVEMENT M ON
           S.ACCOUNT_ID=M.ACCOUNT_ID WHERE S.STATE='P'
           END-EXEC.
           IF SQLCODE NOT = ZERO AND SQLCODE NOT = 100
               DISPLAY "SQLCODE=" SQLCODE
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
               GOBACK
           END-IF.
           EXEC SQL
             UPDATE SYNTH.BG_STATEMENT SET STATE='C' WHERE STATE='P'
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
