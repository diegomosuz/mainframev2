       IDENTIFICATION DIVISION.
       PROGRAM-ID. AM4C0010.
      *Sincroniza compras pendientes cuyo hold fue liberado por BG. No
      *consume ni contabiliza.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       01 WS-COUNT PIC S9(9) COMP-5.
       01 WS-NET PIC S9(13)V99 COMP-3.
       PROCEDURE DIVISION.
           MOVE ZERO TO RETURN-CODE.
           EXEC SQL
             UPDATE SYNTH.AM_PURCHASE AS P SET STATE='R' WHERE STATE='P'
           AND EXISTS ( SELECT 1 FROM SYNTH.BG_HOLD H WHERE
           H.REF_ID=P.REF_ID AND H.ACCOUNT_ID=P.ACCOUNT_ID AND
           H.STATE='R')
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
