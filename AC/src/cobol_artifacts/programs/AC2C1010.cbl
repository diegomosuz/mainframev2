       IDENTIFICATION DIVISION.
       PROGRAM-ID. AC2C1010.
      *Persistencia DB2: Validar facultad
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
             SELECT STATE INTO :CX-STATE FROM SYNTH.AC_FACULTY WHERE
           USER_ID=:CX-USER AND OP_CODE=:CX-OP AND BRANCH_ID=:CX-BRANCH
           AND STATE='A'
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'AC0001' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
           GOBACK.
