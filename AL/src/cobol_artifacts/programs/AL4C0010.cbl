       IDENTIFICATION DIVISION.
       PROGRAM-ID. AL4C0010.
      *Cuenta eventos de monitoreo del día y totaliza importes.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       01 WS-COUNT PIC S9(9) COMP-5.
       01 WS-NET PIC S9(13)V99 COMP-3.
       PROCEDURE DIVISION.
           MOVE ZERO TO RETURN-CODE.
           EXEC SQL
             SELECT COUNT( *)  INTO :WS-COUNT FROM SYNTH.AL_EVENT WHERE
           EVENT_DATE=CURRENT DATE
           END-EXEC.
           IF SQLCODE NOT = ZERO AND SQLCODE NOT = 100
               DISPLAY "SQLCODE=" SQLCODE
               EXEC SQL ROLLBACK END-EXEC
               MOVE 12 TO RETURN-CODE
               GOBACK
           END-IF.
           DISPLAY "TOTAL=" WS-COUNT.
           EXEC SQL
             SELECT COALESCE( SUM( AMOUNT) , 0)  INTO :WS-NET FROM
           SYNTH.AL_EVENT WHERE EVENT_DATE=CURRENT DATE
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
