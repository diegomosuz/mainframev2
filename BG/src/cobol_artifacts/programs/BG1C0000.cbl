       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG1C0000.
      *Entrada 3270: despacha por EIBTRNID; propietario de UOW.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY ACNC002.
       COPY ACNC011B.
       COPY BGNM140.
       COPY BGNC0010.
       COPY BGNC0020.
       COPY BGNC0050.
       COPY BGNC0060.
       COPY BGNC0070.
       COPY BGNC0080.
       COPY BGNC0090.
       COPY BGNC0110.
       COPY BGNC0120.
       COPY BGNC0130.
       COPY BGNC0140.
       COPY BGNC0150.
       COPY BGNC0160.
       COPY BGNC0170.
       COPY BGNC0180.
       COPY BGNC0190.
       COPY BGNC0200.
       COPY BGNC0210.
       COPY BGNC0220.
       COPY BGNC0230.
       COPY BGNC0240.
       COPY BGNC0250.
       COPY BGNC0260.
       COPY BGNC0270.
       COPY BGNC0280.
       COPY BGNC0290.
       01 WS-COMM.
          COPY ACNC001.
       01 WS-LENGTH PIC S9(4) COMP VALUE 181.
       01 WS-OUT PIC X(79).
       01 WS-BAL PIC -9(13).99.
       01 WS-AVL PIC -9(13).99.
       01 WS-TEXT-LEN PIC S9(4) COMP VALUE 79.
       01 WS-WRITE PIC X VALUE SPACE.
       PROCEDURE DIVISION.
           INITIALIZE WS-COMM WS-MAP-IN.
           MOVE CC-VERSION TO CX-VERSION.
           MOVE EIBTRNID TO CX-OP.
           EXEC CICS RECEIVE MAP('BGMAP') MAPSET('BGM140')
               INTO(WS-MAP-IN) RESP(WS-RESP)
           END-EXEC.
           IF WS-RESP = DFHRESP(MAPFAIL)
               EXEC CICS SEND MAP('BGMAP') MAPSET('BGM140')
                    MAPONLY ERASE END-EXEC
               EXEC CICS RETURN TRANSID(EIBTRNID) END-EXEC
           END-IF.
           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC CICS ABEND ABCODE('RECV') NODUMP END-EXEC
           END-IF.
           EXEC CICS ASSIGN USERID(CX-USER) END-EXEC.
           IF SUCL > ZERO MOVE SUCI TO CX-BRANCH END-IF.
           IF CTAL > ZERO MOVE CTAI TO CX-ACCOUNT END-IF.
           IF DSTL > ZERO MOVE DSTI TO CX-TARGET END-IF.
           IF CLIL > ZERO MOVE CLII TO CX-CUSTOMER END-IF.
           IF PRDL > ZERO MOVE PRDI TO CX-PRODUCT END-IF.
           IF MONL > ZERO MOVE MONI TO CX-CURRENCY END-IF.
           IF REFL > ZERO MOVE REFI TO CX-REF END-IF.
           IF RELL > ZERO MOVE RELI TO CX-RELATED END-IF.
           IF TIPL > ZERO MOVE TIPI TO CX-KIND END-IF.
           IF IMPI NOT = SPACES
               IF FUNCTION TEST-NUMVAL(IMPI) NOT = ZERO
                   MOVE 'AC0003' TO CX-RESULT
                   PERFORM 9000-FINISH
               END-IF
               COMPUTE CX-AMOUNT = FUNCTION NUMVAL(IMPI)
                   ON SIZE ERROR MOVE 'AC0003' TO CX-RESULT
                   PERFORM 9000-FINISH
               END-COMPUTE
           END-IF.
           IF LIMI NOT = SPACES
               IF FUNCTION TEST-NUMVAL(LIMI) NOT = ZERO
                   MOVE 'AC0003' TO CX-RESULT
                   PERFORM 9000-FINISH
               END-IF
               COMPUTE CX-LIMIT = FUNCTION NUMVAL(LIMI)
                   ON SIZE ERROR MOVE 'AC0003' TO CX-RESULT
                   PERFORM 9000-FINISH
               END-COMPUTE
           END-IF.
           IF RETI NOT = SPACES
               IF FUNCTION TEST-NUMVAL(RETI) NOT = ZERO
                   MOVE 'AC0003' TO CX-RESULT
                   PERFORM 9000-FINISH
               END-IF
               COMPUTE CX-HELD = FUNCTION NUMVAL(RETI)
                   ON SIZE ERROR MOVE 'AC0003' TO CX-RESULT
                   PERFORM 9000-FINISH
               END-COMPUTE
           END-IF.
           IF FECL > ZERO MOVE FECI TO CX-DATE END-IF.
           EVALUATE CX-OP
             WHEN OP-BG01
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0010') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG02
               MOVE 'N' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0020') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG05
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0050') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG06
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0060') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG07
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0070') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG08
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0080') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG09
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0090') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG11
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0110') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG12
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0120') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG13
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0130') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG14
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0140') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG15
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0150') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG16
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0160') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG17
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0170') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG18
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0180') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG19
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0190') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG20
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0200') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG21
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0210') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG22
               MOVE 'N' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0220') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG23
               MOVE 'N' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0230') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG24
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0240') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG25
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0250') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG26
               MOVE 'Y' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0260') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG27
               MOVE 'N' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0270') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG28
               MOVE 'N' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0280') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OP-BG29
               MOVE 'N' TO WS-WRITE
               EXEC CICS LINK
                 PROGRAM('BG2C0290') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
             WHEN OTHER
               MOVE 'AC0003' TO CX-RESULT
           END-EVALUATE.
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'AC0006' TO CX-RESULT
           END-IF.
           IF CX-RESULT = CC-OK AND WS-WRITE = 'Y'
               AND CX-REF NOT = SPACES
               EXEC CICS LINK
                 PROGRAM('AC2C0040') COMMAREA(WS-COMM)
                 LENGTH(WS-LENGTH) RESP(WS-RESP) END-EXEC
               IF WS-RESP NOT = DFHRESP(NORMAL)
                   MOVE 'AC0006' TO CX-RESULT
               END-IF
           END-IF.
           PERFORM 9000-FINISH.
       9000-FINISH.
           IF CX-RESULT = CC-OK
               EXEC CICS SYNCPOINT RESP(WS-RESP) END-EXEC
               IF WS-RESP NOT = DFHRESP(NORMAL)
                   MOVE 'AC0011' TO CX-RESULT
               END-IF
           ELSE
               EXEC CICS SYNCPOINT ROLLBACK END-EXEC
           END-IF.
           MOVE CX-BALANCE TO WS-BAL.
           MOVE CX-AVAILABLE TO WS-AVL.
           MOVE SPACES TO WS-OUT.
           IF WS-WRITE = 'Y' OR CX-RESULT NOT = CC-OK
               STRING CX-RESULT " CTA=" CX-ACCOUNT
                   DELIMITED BY SIZE INTO WS-OUT END-STRING
           ELSE
               STRING CX-RESULT " CTA=" CX-ACCOUNT
                   " SALDO=" WS-BAL " DISP=" WS-AVL
                   DELIMITED BY SIZE INTO WS-OUT END-STRING
           END-IF.
           EXEC CICS SEND TEXT FROM(WS-OUT) LENGTH(WS-TEXT-LEN)
               ERASE END-EXEC.
           EXEC CICS RETURN END-EXEC.
