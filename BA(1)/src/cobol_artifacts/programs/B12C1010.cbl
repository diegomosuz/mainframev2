       IDENTIFICATION DIVISION.
       PROGRAM-ID. B12C1010.
      *Persistencia DB2: Consultar archivo contable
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
             SELECT COALESCE( SUM( AMOUNT) , 0) , COUNT( *)  INTO
           :CX-BALANCE, :CX-AVAILABLE FROM SYNTH.B1_HISTORY WHERE
           REF_ID=:CX-REF AND ACCOUNT_ID=:CX-ACCOUNT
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
