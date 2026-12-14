       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG2C0110.
      *Cancela cuenta A/B/D si saldo contable y retenciones son cero,
      *no hay tarjetas ni préstamos vigentes. Conserva histórico.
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
           CALL 'BG7C0110' USING DFHCOMMAREA.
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
      *Serializar cierre frente a altas de vínculos
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('BG2C0100')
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
      *Consultar tarjetas activas o bloqueadas
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('AM2C0010')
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
      *Consultar préstamos vigentes
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('AP2C0010')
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
           CALL 'BG2C1110' USING DFHCOMMAREA.
           IF CX-RESULT NOT = CC-OK GOBACK END-IF.
           MOVE CC-OK TO CX-RESULT.
           GOBACK.
