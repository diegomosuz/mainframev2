       IDENTIFICATION DIVISION.
       PROGRAM-ID. AP4C0010.
      *Cuenta préstamos vigentes y suma capital pendiente.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       01 WS-COUNT PIC S9(9) COMP-5.
       01 WS-NET PIC S9(13)V99 COMP-3.
       PROCEDURE DIVISION.
           MOVE ZERO TO RETURN-CODE.
           EXEC SQL
             SELECT COUNT( *)  INTO :WS-COUNT FROM SYNTH.AP_LOAN WHERE
           STATE='A'
           END-EXEC.
           IF SQLCODE NOT = ZERO AND SQLCODE NOT = 100
               DISPLAY "SQLCODE=" SQLCODE
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
               GOBACK
           END-IF.
           DISPLAY "TOTAL=" WS-COUNT.
           EXEC SQL
             SELECT COALESCE( SUM( OUTSTANDING) , 0)  INTO :WS-NET FROM
           SYNTH.AP_LOAN WHERE STATE='A'
           END-EXEC.
           IF SQLCODE NOT = ZERO AND SQLCODE NOT = 100
               DISPLAY "SQLCODE=" SQLCODE
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
               GOBACK
           END-IF.
           DISPLAY "NETO=" WS-NET.
           EXEC SQL COMMIT END-EXEC.
           IF SQLCODE NOT = ZERO
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
           END-IF.
           GOBACK.
