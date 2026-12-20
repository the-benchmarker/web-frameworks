>>SOURCE FORMAT FREE
*> the-benchmarker's scenario v1 on Necronomicon, an HTTP/1.1 framework in COBOL:
*> three routes on port 3000.
IDENTIFICATION DIVISION.
PROGRAM-ID. server.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 PORT                    BINARY-LONG VALUE 3000.
PROCEDURE DIVISION.
    CALL "nec-listen" USING PORT
    CALL "nec-route" USING "GET"  "/"          "empty"
    CALL "nec-route" USING "GET"  "/user/{id}" "user-id"
    CALL "nec-route" USING "POST" "/user"      "empty"
    CALL "nec-run"
    STOP RUN.
END PROGRAM server.

*> GET / and POST /user: 200, an empty body
IDENTIFICATION DIVISION.
PROGRAM-ID. empty.
DATA DIVISION.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    GOBACK.
END PROGRAM empty.

*> GET /user/{id}: the id, percent-decoded, as plain text; 400 when it does not
*> decode
IDENTIFICATION DIVISION.
PROGRAM-ID. user-id.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 DECODED                 PIC X(4096).
01 DECODED-LEN             BINARY-LONG.
01 DECODED-OK              PIC X.
01 STATUS-400              BINARY-SHORT UNSIGNED VALUE 400.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    IF NEC-ARG-LEN(1) > 4096
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    CALL "nec-url-decode" USING NEC-REQ-BYTES(NEC-ARG-AT(1):) NEC-ARG-LEN(1) DECODED
        DECODED-LEN DECODED-OK
    IF DECODED-OK = "N"
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    SET NEC-TYPE-TEXT TO TRUE
    CALL "nec-write" USING NEC-CTX DECODED DECODED-LEN
    GOBACK.
END PROGRAM user-id.
