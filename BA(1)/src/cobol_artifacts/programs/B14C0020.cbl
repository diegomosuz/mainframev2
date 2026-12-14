       IDENTIFICATION DIVISION.
       PROGRAM-ID. B14C0020.
      *Genera detalle persistente de partidas históricas para
      *solicitudes pendientes y las completa; la entrega por canal
      *externo queda fuera de alcance.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       01 WS-COUNT PIC S9(9) COMP-5.
       01 WS-NET PIC S9(13)V99 COMP-3.
       PROCEDURE DIVISION.
           MOVE ZERO TO RETURN-CODE.
           EXEC SQL
             INSERT INTO SYNTH.B1_EXPORT_LINE SELECT X.REF_ID, H.REF_ID,
           H.ACCOUNT_ID, H.KIND, H.LEG, H.CURRENCY, H.AMOUNT,
           H.EVENT_DATE FROM SYNTH.B1_EXPORT X JOIN SYNTH.B1_HISTORY H
           ON X.ACCOUNT_ID=H.ACCOUNT_ID WHERE X.STATE='P'
           END-EXEC.
           IF SQLCODE NOT = ZERO AND SQLCODE NOT = 100
               DISPLAY "SQLCODE=" SQLCODE
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
               GOBACK
           END-IF.
           EXEC SQL
             UPDATE SYNTH.B1_EXPORT SET STATE='C' WHERE STATE='P'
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
