       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG2C1220.
      *Persistencia DB2: Consultar movimiento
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
             SELECT AMOUNT, CURRENCY, EVENT_DATE, RELATED INTO
           :CX-AMOUNT, :CX-CURRENCY, :CX-DATE, :CX-RELATED FROM
           SYNTH.BG_MOVEMENT WHERE ACCOUNT_ID=:CX-ACCOUNT AND
           REF_ID=:CX-REF AND KIND=:CX-KIND
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'AC0008' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
           GOBACK.
