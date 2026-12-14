       IDENTIFICATION DIVISION.
       PROGRAM-ID. AL2C0020.
      *Registra una restricción inicial.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY ACNC002.
       COPY ACNC011B.
       01 WS-LENGTH PIC S9(4) COMP VALUE 181.
       01 WS-SAVED PIC X(181).
       01 WS-DEPENDENCY-RESULT PIC X(6).
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ACNC001.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           IF EIBCALEN NOT = CC-LENGTH
               EXEC CICS ABEND ABCODE('LENG') NODUMP END-EXEC
           END-IF.
           MOVE CC-OK TO CX-RESULT.
           CALL 'AL7C0020' USING DFHCOMMAREA.
           IF CX-RESULT NOT = CC-OK GOBACK END-IF.
      *Validar facultad de la operacion de origen
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('AC2C0010')
                COMMAREA(DFHCOMMAREA)
                LENGTH(WS-LENGTH)
                RESP(WS-RESP) RESP2(WS-RESP2)
           END-EXEC
           MOVE CX-RESULT TO WS-DEPENDENCY-RESULT
           MOVE WS-SAVED TO DFHCOMMAREA
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'AC0006' TO CX-RESULT
               GOBACK
           END-IF
           IF WS-DEPENDENCY-RESULT NOT = CC-OK
               MOVE WS-DEPENDENCY-RESULT TO CX-RESULT
               GOBACK
           END-IF.
      *Verificar existencia del cliente
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('AI2C0050')
                COMMAREA(DFHCOMMAREA)
                LENGTH(WS-LENGTH)
                RESP(WS-RESP) RESP2(WS-RESP2)
           END-EXEC
           MOVE CX-RESULT TO WS-DEPENDENCY-RESULT
           MOVE WS-SAVED TO DFHCOMMAREA
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'AC0006' TO CX-RESULT
               GOBACK
           END-IF
           IF WS-DEPENDENCY-RESULT NOT = CC-OK
               MOVE WS-DEPENDENCY-RESULT TO CX-RESULT
               GOBACK
           END-IF.
           CALL 'AL2C1020' USING DFHCOMMAREA.
           IF CX-RESULT NOT = CC-OK GOBACK END-IF.
           MOVE CC-OK TO CX-RESULT.
           GOBACK.
