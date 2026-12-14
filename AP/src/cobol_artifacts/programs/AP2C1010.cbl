       IDENTIFICATION DIVISION.
       PROGRAM-ID. AP2C1010.
      *Persistencia DB2: Verificar préstamos vigentes
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY ACNC002.
       COPY ACNC0112.
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ACNC001.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           MOVE CC-OK TO CX-RESULT.
           EXEC SQL
             SELECT COUNT( *)  INTO :WS-COUNT FROM SYNTH.AP_LOAN WHERE
           ACCOUNT_ID=:CX-ACCOUNT AND STATE='A'
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'AC0010' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
      *Hay préstamos vigentes.
           IF WS-COUNT > 0
               MOVE 'AP0001' TO CX-RESULT
               GOBACK
           END-IF.
           GOBACK.
