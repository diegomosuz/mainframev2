       IDENTIFICATION DIVISION.
       PROGRAM-ID. AC2C1050.
      *Persistencia DB2: Consultar auditoría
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
             SELECT ACCOUNT_ID,  EVENT_DATE INTO :CX-ACCOUNT, :CX-DATE
           FROM SYNTH.AC_AUDIT WHERE REF_ID=:CX-REF AND OP_CODE=SUBSTR(
           :CX-PRODUCT, 1, 4)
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
