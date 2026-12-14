       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG2C1040.
      *Persistencia DB2: Validar titularidad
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
             SELECT O.STATE INTO :CX-STATE FROM SYNTH.BG_OWNER O JOIN
           SYNTH.BG_ACCOUNT A ON A.ACCOUNT_ID=O.ACCOUNT_ID WHERE
           O.ACCOUNT_ID=:CX-ACCOUNT AND O.CUSTOMER_ID=:CX-CUSTOMER AND
           O.STATE='A' AND A.STATE<>'C'
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'BG0007' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
           GOBACK.
