>>SOURCE FORMAT FREE
*> the-benchmarker's scenario v2 on Necronomicon, an HTTP/1.1 framework in COBOL:
*> six routes on port 3000, a handler for each. The framework does the rest -
*> workers, connections, HTTP/1.1 and chunked bodies, routing, query pairs,
*> percent-decoding, JSON both ways, multipart/form-data.
IDENTIFICATION DIVISION.
PROGRAM-ID. server.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 PORT                    BINARY-LONG VALUE 3000.
PROCEDURE DIVISION.
    CALL "nec-listen" USING PORT
    CALL "nec-route" USING "GET"  "/"                "empty"
    CALL "nec-route" USING "GET"  "/user/{id}"       "user-id"
    CALL "nec-route" USING "POST" "/user"            "empty"
    CALL "nec-route" USING "GET"  "/serialization"   "serialization"
    CALL "nec-route" USING "POST" "/deserialization" "deserialization"
    CALL "nec-route" USING "POST" "/upload"          "upload"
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

*> GET /user/{id}: {"id":"00000042"} for an id of eight ASCII digits once
*> percent-decoded; 400 for anything else
IDENTIFICATION DIVISION.
PROGRAM-ID. user-id.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 SHAPE-BUILT             PIC X VALUE "N".
01 ID-SHAPE.
   COPY "nec-json-shape.cpy".
01 ID-RECORD.
   05 ID-TEXT              PIC X(8).
   05 ID-LEN               BINARY-LONG VALUE 8.
   05 ID-MARK              PIC X VALUE "P".  *> digits: nothing JSON escapes
01 DECODED                 PIC X(64).
01 DECODED-LEN             BINARY-LONG.
01 DECODED-OK              PIC X.
01 STATUS-400              BINARY-SHORT UNSIGNED VALUE 400.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    IF SHAPE-BUILT = "N"
        CALL "nec-shape" USING ID-SHAPE ID-RECORD
        CALL "nec-shape-plain-text" USING ID-SHAPE "id" ID-TEXT ID-LEN ID-MARK
        MOVE "Y" TO SHAPE-BUILT
    END-IF
    IF NEC-ARG-LEN(1) > 64
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    CALL "nec-url-decode" USING NEC-REQ-BYTES(NEC-ARG-AT(1):) NEC-ARG-LEN(1) DECODED
        DECODED-LEN DECODED-OK
    IF DECODED-OK = "N" OR DECODED-LEN NOT = 8
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    IF DECODED(1:8) IS NOT NUMERIC
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    MOVE DECODED(1:8) TO ID-TEXT
    SET NEC-TYPE-JSON TO TRUE
    CALL "nec-json-generate" USING ID-SHAPE ID-RECORD NEC-OUT
    GOBACK.
END PROGRAM user-id.

*> GET /serialization?seed=abcdefgh: 100 {"seed":"abcdefgh"}, built and written
*> on every request. The query is one pair and nothing else, named seed once
*> decoded, of eight lowercase ASCII letters once decoded; 400 for anything else -
*> no seed, two, another parameter, an empty one
IDENTIFICATION DIVISION.
PROGRAM-ID. serialization.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 SHAPE-BUILT             PIC X VALUE "N".
01 SEED-SHAPE.
   COPY "nec-json-shape.cpy".
01 SEED-RECORD.
   05 SEED-TEXT            PIC X(8).
   05 SEED-LEN             BINARY-LONG VALUE 8.
   05 SEED-MARK            PIC X VALUE "P".  *> letters: nothing JSON escapes
01 POS                     BINARY-LONG.
01 FOUND                   PIC X.
01 NAME-AT                 BINARY-LONG.
01 NAME-LEN                BINARY-LONG.
01 VALUE-AT                BINARY-LONG.
01 VALUE-LEN               BINARY-LONG.
01 PAIRS                   BINARY-LONG.
01 PAIR-SPAN               BINARY-LONG.
01 DECODED                 PIC X(64).
01 DECODED-LEN             BINARY-LONG.
01 DECODED-OK              PIC X.
01 I                       BINARY-LONG.
01 STATUS-400              BINARY-SHORT UNSIGNED VALUE 400.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    IF SHAPE-BUILT = "N"
        CALL "nec-shape" USING SEED-SHAPE SEED-RECORD
        CALL "nec-shape-plain-text" USING SEED-SHAPE "seed" SEED-TEXT SEED-LEN SEED-MARK
        MOVE "Y" TO SHAPE-BUILT
    END-IF
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    MOVE ZERO TO POS PAIRS
    PERFORM FOREVER
        CALL "nec-query-next" USING NEC-CTX POS FOUND NAME-AT NAME-LEN VALUE-AT VALUE-LEN
        IF FOUND = "N"
            EXIT PERFORM
        END-IF
        ADD 1 TO PAIRS
        IF PAIRS > 1 OR VALUE-AT = 0 OR NAME-LEN > 64 OR VALUE-LEN > 64
            MOVE STATUS-400 TO NEC-STATUS
            GOBACK
        END-IF
        CALL "nec-url-decode" USING NEC-REQ-BYTES(NAME-AT:) NAME-LEN DECODED DECODED-LEN
            DECODED-OK
        IF DECODED-OK = "N" OR DECODED-LEN NOT = 4
            MOVE STATUS-400 TO NEC-STATUS
            GOBACK
        END-IF
        IF DECODED(1:4) NOT = "seed"
            MOVE STATUS-400 TO NEC-STATUS
            GOBACK
        END-IF
        CALL "nec-url-decode" USING NEC-REQ-BYTES(VALUE-AT:) VALUE-LEN DECODED DECODED-LEN
            DECODED-OK
        IF DECODED-OK = "N" OR DECODED-LEN NOT = 8
            MOVE STATUS-400 TO NEC-STATUS
            GOBACK
        END-IF
        PERFORM VARYING I FROM 1 BY 1 UNTIL I > 8
            IF DECODED(I:1) < "a" OR DECODED(I:1) > "z"
                MOVE STATUS-400 TO NEC-STATUS
                GOBACK
            END-IF
        END-PERFORM
        MOVE DECODED(1:8) TO SEED-TEXT
        MOVE NAME-LEN TO PAIR-SPAN
        ADD 1 TO PAIR-SPAN
        ADD VALUE-LEN TO PAIR-SPAN
    END-PERFORM
    *> one pair, and nothing else in the query: no "&" before or after it
    IF PAIRS = 0 OR PAIR-SPAN NOT = NEC-QUERY-LEN
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    SET NEC-TYPE-JSON TO TRUE
    CALL "nec-write-text" USING NEC-CTX "["
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 100
        IF I > 1
            CALL "nec-write-text" USING NEC-CTX ","
        END-IF
        CALL "nec-json-generate" USING SEED-SHAPE SEED-RECORD NEC-OUT
    END-PERFORM
    CALL "nec-write-text" USING NEC-CTX "]"
    GOBACK.
END PROGRAM serialization.

*> POST /deserialization: {"count":100,"checksum":N} for a JSON object whose
*> items are 100 objects, each with an id that is a whole number from 0 to
*> 1,000,000 (2, 2.0 and 2e0 alike); N their sum. 415 for a body that is not
*> JSON by its media type, looked at before anything else; 400 for any query,
*> for what is not JSON, and for anything else
IDENTIFICATION DIVISION.
PROGRAM-ID. deserialization.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 SHAPE-BUILT             PIC X VALUE "N".
01 SUM-SHAPE.
   COPY "nec-json-shape.cpy".
01 SUM-RECORD.
   05 SUM-COUNT            BINARY-LONG.
   05 SUM-CHECKSUM         BINARY-DOUBLE.
01 BODY-DOC.
   COPY "nec-json.cpy".
01 CT-AT                   BINARY-LONG.
01 CT-LEN                  BINARY-LONG.
01 P                       BINARY-LONG.
01 CT-END                  BINARY-LONG.
01 MEDIA                   PIC X(128).
01 MEDIA-LEN               BINARY-LONG.
01 SUFFIX-AT               BINARY-LONG.
01 SLASH-AT                BINARY-LONG.
01 IS-JSON                 PIC X.
01 ROOT                    BINARY-LONG.
01 ITEMS                   BINARY-LONG.
01 SLOT                    BINARY-LONG.
01 ITEM                    BINARY-LONG.
01 ID-NODE                 BINARY-LONG.
01 ID-VALUE                BINARY-DOUBLE.
01 ID-SMALL                BINARY-LONG.       *> the same, once it is known to fit
01 ID-OK                   PIC X.            *> Y once every item is checked
01 WHOLE                   PIC X.
01 I                       BINARY-LONG.
01 TWO                     BINARY-LONG VALUE 2.
01 FIVE                    BINARY-LONG VALUE 5.
01 UPPER-LETTERS           PIC X(26) VALUE "ABCDEFGHIJKLMNOPQRSTUVWXYZ".
01 LOWER-LETTERS           PIC X(26) VALUE "abcdefghijklmnopqrstuvwxyz".
01 STATUS-400              BINARY-SHORT UNSIGNED VALUE 400.
01 STATUS-415              BINARY-SHORT UNSIGNED VALUE 415.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
COPY "nec-json-nodes.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    IF SHAPE-BUILT = "N"
        CALL "nec-shape" USING SUM-SHAPE SUM-RECORD
        CALL "nec-shape-int" USING SUM-SHAPE "count" SUM-COUNT
        CALL "nec-shape-long" USING SUM-SHAPE "checksum" SUM-CHECKSUM
        MOVE "Y" TO SHAPE-BUILT
    END-IF
    PERFORM CHECK-MEDIA-TYPE
    IF IS-JSON = "N"
        MOVE STATUS-415 TO NEC-STATUS
        GOBACK
    END-IF
    IF NEC-QUERY-LEN > 0
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    CALL "nec-json-body" USING NEC-CTX BODY-DOC
    PERFORM SUM-ITEMS
    CALL "nec-json-free" USING BODY-DOC
    IF ID-OK = "N"
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    MOVE 100 TO SUM-COUNT
    SET NEC-TYPE-JSON TO TRUE
    CALL "nec-json-generate" USING SUM-SHAPE SUM-RECORD NEC-OUT
    GOBACK.

CHECK-MEDIA-TYPE.
    *> application/json, a +json type, text/x-json or application/jsonrequest, in
    *> any case, with any parameters
    MOVE "N" TO IS-JSON
    CALL "nec-find-header" USING NEC-CTX "content-type" CT-AT CT-LEN
    IF CT-LEN = 0
        EXIT PARAGRAPH
    END-IF
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    MOVE CT-AT TO P
    MOVE CT-AT TO CT-END
    ADD CT-LEN TO CT-END
    PERFORM UNTIL P >= CT-END
        IF NEC-REQ-BYTES(P:1) NOT = " " AND NEC-REQ-BYTES(P:1) NOT = X"09"
            EXIT PERFORM
        END-IF
        ADD 1 TO P
    END-PERFORM
    MOVE ZERO TO MEDIA-LEN SLASH-AT
    MOVE SPACES TO MEDIA
    PERFORM UNTIL P >= CT-END
        IF NEC-REQ-BYTES(P:1) = ";" OR NEC-REQ-BYTES(P:1) = " "
           OR NEC-REQ-BYTES(P:1) = X"09"
            EXIT PERFORM
        END-IF
        IF MEDIA-LEN = 128
            EXIT PARAGRAPH
        END-IF
        ADD 1 TO MEDIA-LEN
        MOVE NEC-REQ-BYTES(P:1) TO MEDIA(MEDIA-LEN:1)
        IF MEDIA(MEDIA-LEN:1) = "/"
            IF SLASH-AT > 0
                EXIT PARAGRAPH                  *> a second slash
            END-IF
            MOVE MEDIA-LEN TO SLASH-AT
        END-IF
        ADD 1 TO P
    END-PERFORM
    *> after the type and subtype: spaces, then parameters or nothing
    PERFORM UNTIL P >= CT-END
        IF NEC-REQ-BYTES(P:1) NOT = " " AND NEC-REQ-BYTES(P:1) NOT = X"09"
            EXIT PERFORM
        END-IF
        ADD 1 TO P
    END-PERFORM
    IF P < CT-END
        IF NEC-REQ-BYTES(P:1) NOT = ";"
            EXIT PARAGRAPH
        END-IF
    END-IF
    INSPECT MEDIA CONVERTING UPPER-LETTERS TO LOWER-LETTERS
    IF MEDIA = "application/json" OR MEDIA = "text/x-json"
       OR MEDIA = "application/jsonrequest"
        MOVE "Y" TO IS-JSON
        EXIT PARAGRAPH
    END-IF
    *> a structured syntax suffix: a type, a slash, a subtype ending in +json
    MOVE SLASH-AT TO SUFFIX-AT
    ADD 5 TO SUFFIX-AT
    IF SLASH-AT > 1 AND MEDIA-LEN > SUFFIX-AT
        MOVE MEDIA-LEN TO SUFFIX-AT
        SUBTRACT 4 FROM SUFFIX-AT
        IF MEDIA(SUFFIX-AT:5) = "+json"
            MOVE "Y" TO IS-JSON
        END-IF
    END-IF.

SUM-ITEMS.
    *> ID-OK N unless the document is {"items": [100 objects with an id each]}
    MOVE "N" TO ID-OK
    MOVE ZERO TO SUM-CHECKSUM
    IF NJ-ERROR OF BODY-DOC NOT = 0
        EXIT PARAGRAPH
    END-IF
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR OF BODY-DOC
    SET ADDRESS OF NJ-SLOTS TO NJ-SLOTS-PTR OF BODY-DOC
    MOVE NJ-ROOT OF BODY-DOC TO ROOT
    IF NOT NJ-OBJECT(ROOT)
        EXIT PARAGRAPH
    END-IF
    CALL "nec-json-find" USING BODY-DOC ROOT "items" FIVE ITEMS
    IF ITEMS = 0
        EXIT PARAGRAPH
    END-IF
    IF NOT NJ-ARRAY(ITEMS) OR NJ-LEN(ITEMS) NOT = 100
        EXIT PARAGRAPH
    END-IF
    MOVE NJ-AT(ITEMS) TO SLOT
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 100
        MOVE NJ-SLOT(SLOT) TO ITEM
        ADD 1 TO SLOT
        IF NOT NJ-OBJECT(ITEM)
            EXIT PARAGRAPH
        END-IF
        CALL "nec-json-find" USING BODY-DOC ITEM "id" TWO ID-NODE
        IF ID-NODE = 0
            EXIT PARAGRAPH
        END-IF
        EVALUATE TRUE
            WHEN NJ-INT(ID-NODE)
                MOVE NJ-INT-VALUE(ID-NODE) TO ID-VALUE
            WHEN NJ-REAL(ID-NODE)
                CALL "whole-id" USING NJ-INT-VALUE(ID-NODE) NJ-LEN(ID-NODE) ID-VALUE WHOLE
                IF WHOLE = "N"
                    EXIT PARAGRAPH
                END-IF
            WHEN OTHER
                EXIT PARAGRAPH
        END-EVALUATE
        IF ID-VALUE < 0 OR ID-VALUE > 1000000
            EXIT PARAGRAPH
        END-IF
        MOVE ID-VALUE TO ID-SMALL
        ADD ID-SMALL TO SUM-CHECKSUM
    END-PERFORM
    MOVE "Y" TO ID-OK.
END PROGRAM deserialization.

*> whole-id mantissa power value ok: a JSON real, mantissa x 10 ** power, as the
*> whole number it is, or ok N when it has a fraction or is past 1,000,000. Its
*> DIVIDE and MULTIPLY are kept out of the handler, whose every call would
*> otherwise make room for decimal arithmetic.
IDENTIFICATION DIVISION.
PROGRAM-ID. whole-id.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 M                       BINARY-DOUBLE.
01 P                       BINARY-LONG.
01 R                       BINARY-DOUBLE.
LINKAGE SECTION.
01 W-MANTISSA              BINARY-DOUBLE.
01 W-POWER                 BINARY-LONG.
01 W-VALUE                 BINARY-DOUBLE.
01 W-OK                    PIC X.
PROCEDURE DIVISION USING W-MANTISSA W-POWER W-VALUE W-OK.
    MOVE "N" TO W-OK
    MOVE ZERO TO W-VALUE
    MOVE W-MANTISSA TO M
    MOVE W-POWER TO P
    IF M = 0
        MOVE "Y" TO W-OK
        GOBACK
    END-IF
    IF M < 0
        GOBACK
    END-IF
    PERFORM UNTIL P >= 0
        DIVIDE M BY 10 GIVING M REMAINDER R
        IF R NOT = 0
            GOBACK
        END-IF
        ADD 1 TO P
    END-PERFORM
    PERFORM UNTIL P = 0
        IF M > 1000000
            GOBACK
        END-IF
        MULTIPLY 10 BY M
        SUBTRACT 1 FROM P
    END-PERFORM
    IF M > 1000000
        GOBACK
    END-IF
    MOVE M TO W-VALUE
    MOVE "Y" TO W-OK
    GOBACK.
END PROGRAM whole-id.

*> POST /upload: {"first_byte":97,"last_byte":100,"checksum":"<SHA-256>"} for a
*> multipart/form-data body with exactly one uploaded file named file, read
*> through nec-form-parse; null bytes for an empty file. A file input left empty
*> (filename="") does not count. 415 for another media type, 400 for no file,
*> two, a field named file that is no file, or a body that is not multipart.
IDENTIFICATION DIVISION.
PROGRAM-ID. upload.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 UPLOAD-FORM.
   COPY "nec-form.cpy".
01 FILE-COUNT              BINARY-LONG.
01 FILE-PART               BINARY-LONG.
01 I                       BINARY-LONG.
01 DATA-AT                 BINARY-LONG.
01 DATA-LEN                BINARY-LONG.
01 LAST-AT                 BINARY-LONG.
01 SKIP                    BINARY-LONG.
01 DATA-PTR                USAGE POINTER.
01 NULL-PTR                USAGE POINTER VALUE NULL.
01 SHA-256                 USAGE POINTER.
01 DIGEST                  PIC X(64).
01 DIGEST-LEN              BINARY-LONG UNSIGNED.
01 HEX                     PIC X(64).
01 HEX-AT                  BINARY-LONG.
01 PAIR-AT                 BINARY-LONG.
01 BYTE-X                  PIC X.
01 BYTE-N REDEFINES BYTE-X BINARY-CHAR UNSIGNED.
01 FIRST-BYTE              BINARY-LONG.
01 LAST-BYTE               BINARY-LONG.
01 CALL-RESULT             BINARY-LONG.
01 HEX-PAIRS               PIC X(512) VALUE
        "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f"
      & "202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f"
      & "404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f"
      & "606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f"
      & "808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f"
      & "a0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebf"
      & "c0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedf"
      & "e0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff".
01 RESP-DOC.
   COPY "nec-json.cpy".
01 ROOT                    BINARY-LONG.
01 NODE                    BINARY-LONG.
01 EIGHT                   BINARY-LONG VALUE 8.
01 NINE                    BINARY-LONG VALUE 9.
01 TEN                     BINARY-LONG VALUE 10.
01 SIXTY-FOUR              BINARY-LONG VALUE 64.
01 STATUS-400              BINARY-SHORT UNSIGNED VALUE 400.
01 STATUS-415              BINARY-SHORT UNSIGNED VALUE 415.
01 STATUS-500              BINARY-SHORT UNSIGNED VALUE 500.
01 CT-AT                   BINARY-LONG.
01 CT-LEN                  BINARY-LONG.
01 CT-END                  BINARY-LONG.
01 CT-POS                  BINARY-LONG.
01 PARAM-AT                BINARY-LONG.
01 PARAM-LEN               BINARY-LONG.
01 PARAM-NAME              PIC X(8).
01 PARAM-IS-BOUNDARY       PIC X.
01 BOUNDARY-FOUND          PIC X.
01 BOUNDARY-OK             PIC X.
01 BOUNDARY-QUOTED         PIC X.
01 BOUNDARY-LEN            BINARY-LONG.
01 BOUNDARY-CHAR           PIC X.
01 BOUNDARY-LAST           PIC X.
01 BOUNDARY-MATCHES        BINARY-LONG.
01 BOUNDARY-CHARS          PIC X(74) VALUE
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789'()+_,-./:=?".
01 BOUNDARY-TOKEN-CHARS    PIC X(69) VALUE
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789'+_-.".
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
COPY "nec-json-nodes.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    CALL "nec-form-parse" USING NEC-CTX UPLOAD-FORM
    IF NF-ERROR = 1
        MOVE STATUS-415 TO NEC-STATUS
        GOBACK
    END-IF
    IF NF-ERROR NOT = 0
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    *> RFC 2046 section 5.1.1: validate the boundary parameter as well as
    *> the multipart body. The framework parser accepts invalid boundaries.
    PERFORM VALIDATE-BOUNDARY
    IF BOUNDARY-OK NOT = "Y"
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    SET ADDRESS OF NEC-BODY-BYTES TO NEC-BODY-PTR
    MOVE ZERO TO FILE-COUNT FILE-PART
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > NF-PART-COUNT
        IF NF-NAME-LEN(I) = 4
            IF NEC-BODY-BYTES(NF-NAME-AT(I):4) = "file"
                IF NF-FILE(I)
                    IF NF-FILENAME-LEN(I) > 0
                        ADD 1 TO FILE-COUNT
                        MOVE I TO FILE-PART
                    END-IF
                ELSE
                    ADD 2 TO FILE-COUNT         *> a field named file, but no file
                END-IF
            END-IF
        END-IF
    END-PERFORM
    IF FILE-COUNT NOT = 1
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    MOVE NF-DATA-AT(FILE-PART) TO DATA-AT
    MOVE NF-DATA-LEN(FILE-PART) TO DATA-LEN
    *> SHA-256 of every byte of it, by OpenSSL
    MOVE DATA-AT TO SKIP
    SUBTRACT 1 FROM SKIP
    SET DATA-PTR TO NEC-BODY-PTR
    SET DATA-PTR UP BY SKIP
    CALL "EVP_sha256" RETURNING SHA-256
    CALL "EVP_Digest" USING BY VALUE DATA-PTR BY VALUE DATA-LEN BY REFERENCE DIGEST
        BY REFERENCE DIGEST-LEN BY VALUE SHA-256 BY VALUE NULL-PTR RETURNING CALL-RESULT
    IF CALL-RESULT NOT = 1 OR DIGEST-LEN NOT = 32
        MOVE STATUS-500 TO NEC-STATUS
        GOBACK
    END-IF
    MOVE 1 TO HEX-AT
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 32
        MOVE DIGEST(I:1) TO BYTE-X
        MOVE BYTE-N TO PAIR-AT
        ADD BYTE-N TO PAIR-AT
        ADD 1 TO PAIR-AT
        MOVE HEX-PAIRS(PAIR-AT:2) TO HEX(HEX-AT:2)
        ADD 2 TO HEX-AT
    END-PERFORM
    CALL "nec-json-new" USING RESP-DOC "o" ROOT
    IF DATA-LEN > 0
        MOVE NEC-BODY-BYTES(DATA-AT:1) TO BYTE-X
        MOVE BYTE-N TO FIRST-BYTE
        MOVE DATA-AT TO LAST-AT
        ADD DATA-LEN TO LAST-AT
        SUBTRACT 1 FROM LAST-AT
        MOVE NEC-BODY-BYTES(LAST-AT:1) TO BYTE-X
        MOVE BYTE-N TO LAST-BYTE
        CALL "nec-json-add" USING RESP-DOC ROOT "first_byte" TEN "i" NODE
        SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR OF RESP-DOC
        MOVE FIRST-BYTE TO NJ-INT-VALUE(NODE)
        CALL "nec-json-add" USING RESP-DOC ROOT "last_byte" NINE "i" NODE
        SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR OF RESP-DOC
        MOVE LAST-BYTE TO NJ-INT-VALUE(NODE)
    ELSE
        CALL "nec-json-add" USING RESP-DOC ROOT "first_byte" TEN "n" NODE
        CALL "nec-json-add" USING RESP-DOC ROOT "last_byte" NINE "n" NODE
    END-IF
    CALL "nec-json-add" USING RESP-DOC ROOT "checksum" EIGHT "s" NODE
    CALL "nec-json-set-string" USING RESP-DOC NODE HEX SIXTY-FOUR
    SET NEC-TYPE-JSON TO TRUE
    CALL "nec-json-write" USING RESP-DOC ROOT NEC-OUT
    CALL "nec-json-free" USING RESP-DOC
    GOBACK.

VALIDATE-BOUNDARY.
    MOVE "N" TO BOUNDARY-OK BOUNDARY-FOUND
    CALL "nec-find-header" USING NEC-CTX "content-type" CT-AT CT-LEN
    IF CT-LEN = 0
        EXIT PARAGRAPH
    END-IF
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    COMPUTE CT-END = CT-AT + CT-LEN
    MOVE CT-AT TO CT-POS
    *> Skip the media type; nec-form-parse has already checked it.
    PERFORM UNTIL CT-POS >= CT-END OR NEC-REQ-BYTES(CT-POS:1) = ";"
        ADD 1 TO CT-POS
    END-PERFORM
    PERFORM UNTIL CT-POS >= CT-END
        IF NEC-REQ-BYTES(CT-POS:1) NOT = ";"
            EXIT PARAGRAPH
        END-IF
        ADD 1 TO CT-POS
        PERFORM SKIP-CT-SPACE
        MOVE CT-POS TO PARAM-AT
        PERFORM UNTIL CT-POS >= CT-END
            IF NEC-REQ-BYTES(CT-POS:1) = "=" OR ";" OR " " OR X"09"
                EXIT PERFORM
            END-IF
            ADD 1 TO CT-POS
        END-PERFORM
        COMPUTE PARAM-LEN = CT-POS - PARAM-AT
        IF PARAM-LEN = 0
            EXIT PARAGRAPH
        END-IF
        MOVE "N" TO PARAM-IS-BOUNDARY
        IF PARAM-LEN = 8
            MOVE FUNCTION LOWER-CASE(NEC-REQ-BYTES(PARAM-AT:8)) TO PARAM-NAME
            IF PARAM-NAME = "boundary"
                IF BOUNDARY-FOUND = "Y"
                    EXIT PARAGRAPH
                END-IF
                MOVE "Y" TO PARAM-IS-BOUNDARY BOUNDARY-FOUND
                MOVE ZERO TO BOUNDARY-LEN
                MOVE SPACE TO BOUNDARY-LAST
            END-IF
        END-IF
        PERFORM SKIP-CT-SPACE
        IF CT-POS >= CT-END OR NEC-REQ-BYTES(CT-POS:1) NOT = "="
            EXIT PARAGRAPH
        END-IF
        ADD 1 TO CT-POS
        PERFORM SKIP-CT-SPACE
        IF CT-POS >= CT-END
            EXIT PARAGRAPH
        END-IF
        MOVE "N" TO BOUNDARY-QUOTED
        IF NEC-REQ-BYTES(CT-POS:1) = '"'
            MOVE "Y" TO BOUNDARY-QUOTED
            ADD 1 TO CT-POS
        END-IF
        PERFORM UNTIL CT-POS >= CT-END
            MOVE NEC-REQ-BYTES(CT-POS:1) TO BOUNDARY-CHAR
            IF BOUNDARY-QUOTED = "Y"
                IF BOUNDARY-CHAR = '"'
                    EXIT PERFORM
                END-IF
                IF BOUNDARY-CHAR = X"5C"
                    ADD 1 TO CT-POS
                    IF CT-POS >= CT-END
                        EXIT PARAGRAPH
                    END-IF
                    MOVE NEC-REQ-BYTES(CT-POS:1) TO BOUNDARY-CHAR
                END-IF
            ELSE
                IF BOUNDARY-CHAR = ";" OR " " OR X"09"
                    EXIT PERFORM
                END-IF
            END-IF
            IF PARAM-IS-BOUNDARY = "Y"
                ADD 1 TO BOUNDARY-LEN
                IF BOUNDARY-LEN > 70
                    EXIT PARAGRAPH
                END-IF
                MOVE ZERO TO BOUNDARY-MATCHES
                IF BOUNDARY-QUOTED = "Y"
                    INSPECT BOUNDARY-CHARS TALLYING BOUNDARY-MATCHES
                        FOR ALL BOUNDARY-CHAR
                    IF BOUNDARY-CHAR NOT = SPACE AND BOUNDARY-MATCHES = 0
                        EXIT PARAGRAPH
                    END-IF
                ELSE
                    INSPECT BOUNDARY-TOKEN-CHARS TALLYING BOUNDARY-MATCHES
                        FOR ALL BOUNDARY-CHAR
                    IF BOUNDARY-MATCHES = 0
                        EXIT PARAGRAPH
                    END-IF
                END-IF
                MOVE BOUNDARY-CHAR TO BOUNDARY-LAST
            END-IF
            ADD 1 TO CT-POS
        END-PERFORM
        IF BOUNDARY-QUOTED = "Y"
            IF CT-POS >= CT-END
                EXIT PARAGRAPH
            END-IF
            ADD 1 TO CT-POS
        END-IF
        IF PARAM-IS-BOUNDARY = "Y"
            IF BOUNDARY-LEN = 0 OR BOUNDARY-LAST = SPACE
                EXIT PARAGRAPH
            END-IF
        END-IF
        PERFORM SKIP-CT-SPACE
    END-PERFORM
    IF BOUNDARY-FOUND = "Y"
        MOVE "Y" TO BOUNDARY-OK
    END-IF.

SKIP-CT-SPACE.
    PERFORM UNTIL CT-POS >= CT-END
        IF NEC-REQ-BYTES(CT-POS:1) NOT = SPACE AND X"09"
            EXIT PERFORM
        END-IF
        ADD 1 TO CT-POS
    END-PERFORM.
END PROGRAM upload.
