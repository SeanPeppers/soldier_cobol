      ******************************************************************
      * COP 4020 Group Project: Soldier FSM
      *
      * A soldier NPC driven by a finite state machine.
      * Input : line 1 = seed (1 to 2147483646)
      *         line 2 = n, the number of iterations (1 to 99999)
      * Output: one line per iteration, then a summary.
      *
      * R1: every subprogram is its own program. Data moves only
      *     through CALL ... USING and the LINKAGE SECTION.
      * R2: a mode is a PIC 9 item with level-88 condition names.
      * R3/R4: the die and the next mode come back through a
      *     BY REFERENCE parameter (COBOL has no return value).
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SOLDIER.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-MAX-SEED             PIC 9(10) VALUE 2147483646.
       01  WS-MAX-N                PIC 9(10) VALUE 99999.
       01  WS-INPUT-STATUS         PIC X.
           88  INPUT-VALID         VALUE 'Y'.
       01  WS-SEED                 PIC 9(10).
       01  WS-N                    PIC 9(10).
       01  WS-ITER                 PIC 9(5) VALUE 0.
       01  WS-SHP                  PIC S9(3) VALUE 10.
       01  WS-EHP                  PIC 9(3) VALUE 0.
       01  WS-MODE                 PIC 9 VALUE 1.
           88  M-HOMING            VALUE 1.
           88  M-PATROLLING        VALUE 2.
           88  M-ATTACKING         VALUE 3.
           88  M-DEFENDING         VALUE 4.
           88  M-RETREATING        VALUE 5.
       01  WS-NEXT-MODE            PIC 9.
       01  WS-EVENT                PIC X(6).
           88  EV-NONE             VALUE '-'.
       01  WS-STATS.
           05  WS-ENCOUNTERS       PIC 9(5) VALUE 0.
           05  WS-DEFEATED         PIC 9(5) VALUE 0.
           05  WS-ESCAPED          PIC 9(5) VALUE 0.
           05  WS-KIA              PIC 9(5) VALUE 0.
      * Mode names in the same order as the mode values 1 to 5.
       01  WS-MODE-NAME-DATA.
           05  FILLER              PIC X(10) VALUE 'HOMING'.
           05  FILLER              PIC X(10) VALUE 'PATROLLING'.
           05  FILLER              PIC X(10) VALUE 'ATTACKING'.
           05  FILLER              PIC X(10) VALUE 'DEFENDING'.
           05  FILLER              PIC X(10) VALUE 'RETREATING'.
       01  WS-MODE-NAMES REDEFINES WS-MODE-NAME-DATA.
           05  WS-MODE-NAME        PIC X(10) OCCURS 5.
       01  WS-MODE-COUNTS.
           05  WS-MODE-COUNT       PIC 9(5) OCCURS 5 VALUE 0.
       01  WS-INDEX                PIC 9.
       01  OUT-LINE.
           05  O-ITER              PIC ZZZZ9.
           05  FILLER              PIC XX VALUE SPACES.
           05  O-MODE              PIC X(10).
           05  FILLER              PIC XX VALUE SPACES.
           05  O-SHP               PIC ZZ9.
           05  FILLER              PIC XX VALUE SPACES.
           05  O-EHP               PIC ZZ9.
           05  FILLER              PIC XX VALUE SPACES.
           05  O-EVENT             PIC X(6).
           05  FILLER              PIC XX VALUE SPACES.
           05  O-NEXT              PIC X(10).
       01  SUMMARY-LINE.
           05  S-LABEL             PIC X(12).
           05  S-COUNT             PIC Z(5)9.
       PROCEDURE DIVISION.
           CALL 'READ-INT' USING BY CONTENT WS-MAX-SEED
                                 BY REFERENCE WS-SEED WS-INPUT-STATUS
           IF INPUT-VALID
               CALL 'READ-INT' USING BY CONTENT WS-MAX-N
                                     BY REFERENCE WS-N WS-INPUT-STATUS
           END-IF
           IF NOT INPUT-VALID
               DISPLAY 'INVALID INPUT'
               STOP RUN
           END-IF

           DISPLAY ' ITER  MODE        SHP  EHP  EVENT   NEXT'
           PERFORM WS-N TIMES
               ADD 1 TO WS-ITER
               ADD 1 TO WS-MODE-COUNT(WS-MODE)
               SET EV-NONE TO TRUE
               EVALUATE TRUE
                   WHEN M-HOMING
                       CALL 'HOMING' USING BY REFERENCE
                           WS-SHP WS-EHP WS-SEED WS-STATS
                           WS-EVENT WS-NEXT-MODE
                   WHEN M-PATROLLING
                       CALL 'PATROLLING' USING BY REFERENCE
                           WS-SHP WS-EHP WS-SEED WS-STATS
                           WS-EVENT WS-NEXT-MODE
                   WHEN M-ATTACKING
                       CALL 'ATTACKING' USING BY REFERENCE
                           WS-SHP WS-EHP WS-SEED WS-STATS
                           WS-EVENT WS-NEXT-MODE
                   WHEN M-DEFENDING
                       CALL 'DEFENDING' USING BY REFERENCE
                           WS-SHP WS-EHP WS-SEED WS-STATS
                           WS-EVENT WS-NEXT-MODE
                   WHEN M-RETREATING
                       CALL 'RETREATING' USING BY REFERENCE
                           WS-SHP WS-EHP WS-SEED WS-STATS
                           WS-EVENT WS-NEXT-MODE
               END-EVALUATE
               MOVE WS-ITER TO O-ITER
               MOVE WS-MODE-NAME(WS-MODE) TO O-MODE
               MOVE WS-SHP TO O-SHP
               MOVE WS-EHP TO O-EHP
               MOVE WS-EVENT TO O-EVENT
               MOVE WS-MODE-NAME(WS-NEXT-MODE) TO O-NEXT
               DISPLAY FUNCTION TRIM(OUT-LINE TRAILING)
               MOVE WS-NEXT-MODE TO WS-MODE
           END-PERFORM

           DISPLAY SPACE
           DISPLAY 'SUMMARY'
           PERFORM VARYING WS-INDEX FROM 1 BY 1 UNTIL WS-INDEX > 5
               MOVE WS-MODE-NAME(WS-INDEX) TO S-LABEL
               MOVE WS-MODE-COUNT(WS-INDEX) TO S-COUNT
               DISPLAY SUMMARY-LINE
           END-PERFORM
           MOVE 'ENCOUNTERS' TO S-LABEL
           MOVE WS-ENCOUNTERS TO S-COUNT
           DISPLAY SUMMARY-LINE
           MOVE 'DEFEATED' TO S-LABEL
           MOVE WS-DEFEATED TO S-COUNT
           DISPLAY SUMMARY-LINE
           MOVE 'ESCAPED' TO S-LABEL
           MOVE WS-ESCAPED TO S-COUNT
           DISPLAY SUMMARY-LINE
           MOVE 'KIA' TO S-LABEL
           MOVE WS-KIA TO S-COUNT
           DISPLAY SUMMARY-LINE
           STOP RUN.
       END PROGRAM SOLDIER.

      ******************************************************************
      * READ-INT: read one input line as a whole number from 1 to
      * L-MAX. L-STATUS is 'Y' when the line is valid, 'N' otherwise.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. READ-INT.
       DATA DIVISION.
       LOCAL-STORAGE SECTION.
       01  LS-LINE                 PIC X(80) VALUE SPACES.
       01  LS-TEXT                 PIC X(80).
       01  LS-LENGTH               PIC 9(3).
       LINKAGE SECTION.
       01  L-MAX                   PIC 9(10).
       01  L-VALUE                 PIC 9(10).
       01  L-STATUS                PIC X.
           88  L-VALID             VALUE 'Y'.
           88  L-INVALID           VALUE 'N'.
       PROCEDURE DIVISION USING L-MAX L-VALUE L-STATUS.
           SET L-INVALID TO TRUE
           MOVE 0 TO L-VALUE
           ACCEPT LS-LINE
      * A pasted line can end in a carriage return or hold a tab.
           INSPECT LS-LINE REPLACING ALL X'0D' BY SPACE
                                     ALL X'09' BY SPACE
      * TEST-NUMVAL returns 0 only when the line holds a number.
           IF LS-LINE = SPACES OR FUNCTION TEST-NUMVAL(LS-LINE) NOT = 0
               GOBACK
           END-IF
      * TEST-NUMVAL also accepts signs and decimal points. A whole
      * number in range is digits only, and at most 10 of them.
           MOVE FUNCTION TRIM(LS-LINE) TO LS-TEXT
           COMPUTE LS-LENGTH = FUNCTION LENGTH(FUNCTION TRIM(LS-LINE))
           IF LS-LENGTH > 10 OR LS-TEXT(1:LS-LENGTH) IS NOT NUMERIC
               GOBACK
           END-IF
           COMPUTE L-VALUE = FUNCTION NUMVAL(LS-LINE)
           IF L-VALUE >= 1 AND L-VALUE <= L-MAX
               SET L-VALID TO TRUE
           END-IF
           GOBACK.
       END PROGRAM READ-INT.

      ******************************************************************
      * ROLL-D6 (R3): Park-Miller generator. Updates the seed through
      * its parameter and returns a die from 1 to 6 in L-DIE.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ROLL-D6.
       DATA DIVISION.
       LOCAL-STORAGE SECTION.
      * 16807 * seed reaches about 3.6E13 (14 digits). A PIC 9(10)
      * item would silently drop the high digits.
       01  LS-PRODUCT              PIC 9(15).
       LINKAGE SECTION.
       01  L-SEED                  PIC 9(10).
       01  L-DIE                   PIC 9.
       PROCEDURE DIVISION USING L-SEED L-DIE.
           COMPUTE LS-PRODUCT = 16807 * L-SEED
           COMPUTE L-SEED = FUNCTION MOD(LS-PRODUCT, 2147483647)
           COMPUTE L-DIE = FUNCTION MOD(L-SEED, 6) + 1
           GOBACK.
       END PROGRAM ROLL-D6.

      ******************************************************************
      * HEAL: add L-AMOUNT to the soldier's health, never above 20.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. HEAL.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-MAX-SHP              PIC 9(2) VALUE 20.
       LINKAGE SECTION.
       01  L-AMOUNT                PIC 9.
       01  L-SHP                   PIC S9(3).
       PROCEDURE DIVISION USING L-AMOUNT L-SHP.
           COMPUTE L-SHP = FUNCTION MIN(L-SHP + L-AMOUNT, WS-MAX-SHP)
           GOBACK.
       END PROGRAM HEAL.

      ******************************************************************
      * COMBAT (R5): one exchange of blows. The two thresholds come in
      * BY CONTENT; a threshold of 0 means that side does not attack.
      * SHP, EHP, and the seed are updated through the parameters.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COMBAT.
       DATA DIVISION.
       LOCAL-STORAGE SECTION.
       01  LS-DIE                  PIC 9.
       LINKAGE SECTION.
       01  L-SOLDIER-NEEDS         PIC 9.
       01  L-ENEMY-NEEDS           PIC 9.
       01  L-SHP                   PIC S9(3).
       01  L-EHP                   PIC 9(3).
       01  L-SEED                  PIC 9(10).
       01  L-STATS.
           05  L-ENCOUNTERS        PIC 9(5).
           05  L-DEFEATED          PIC 9(5).
           05  L-ESCAPED           PIC 9(5).
           05  L-KIA               PIC 9(5).
       01  L-EVENT                 PIC X(6).
           88  EV-DEFEAT           VALUE 'DEFEAT'.
       PROCEDURE DIVISION USING L-SOLDIER-NEEDS L-ENEMY-NEEDS
                                L-SHP L-EHP L-SEED
                                L-STATS L-EVENT.
           IF L-SOLDIER-NEEDS > 0
               CALL 'ROLL-D6' USING BY REFERENCE L-SEED LS-DIE
               IF LS-DIE >= L-SOLDIER-NEEDS
                   CALL 'ROLL-D6' USING BY REFERENCE L-SEED LS-DIE
                   IF LS-DIE >= L-EHP
                       MOVE 0 TO L-EHP
                       ADD 1 TO L-DEFEATED
                       SET EV-DEFEAT TO TRUE
                   ELSE
                       SUBTRACT LS-DIE FROM L-EHP
                   END-IF
               END-IF
           END-IF
           IF L-EHP > 0 AND L-ENEMY-NEEDS > 0
               CALL 'ROLL-D6' USING BY REFERENCE L-SEED LS-DIE
               IF LS-DIE >= L-ENEMY-NEEDS
                   CALL 'ROLL-D6' USING BY REFERENCE L-SEED LS-DIE
                   SUBTRACT LS-DIE FROM L-SHP
               END-IF
           END-IF
           GOBACK.
       END PROGRAM COMBAT.

      ******************************************************************
      * KIA-CHECK: a soldier at 0 health or below is killed in action.
      * Health resets, the enemy is gone, and the next mode is HOMING.
      * The caller tests the event to know whether to stop its steps.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. KIA-CHECK.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-START-SHP            PIC 9(2) VALUE 10.
       LINKAGE SECTION.
       01  L-SHP                   PIC S9(3).
       01  L-EHP                   PIC 9(3).
       01  L-STATS.
           05  L-ENCOUNTERS        PIC 9(5).
           05  L-DEFEATED          PIC 9(5).
           05  L-ESCAPED           PIC 9(5).
           05  L-KIA               PIC 9(5).
       01  L-EVENT                 PIC X(6).
           88  EV-KIA              VALUE 'KIA'.
       01  L-NEXT-MODE             PIC 9.
           88  M-HOMING            VALUE 1.
       PROCEDURE DIVISION USING L-SHP L-EHP L-STATS
                                L-EVENT L-NEXT-MODE.
           IF L-SHP <= 0
               ADD 1 TO L-KIA
               MOVE WS-START-SHP TO L-SHP
               MOVE 0 TO L-EHP
               SET EV-KIA TO TRUE
               SET M-HOMING TO TRUE
           END-IF
           GOBACK.
       END PROGRAM KIA-CHECK.

      ******************************************************************
      * The five mode programs (R4). All share one parameter list and
      * return the next mode in L-NEXT-MODE.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. HOMING.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-FULL-SHP             PIC 9(2) VALUE 20.
       LOCAL-STORAGE SECTION.
       01  LS-DIE                  PIC 9.
       LINKAGE SECTION.
       01  L-SHP                   PIC S9(3).
       01  L-EHP                   PIC 9(3).
       01  L-SEED                  PIC 9(10).
       01  L-STATS.
           05  L-ENCOUNTERS        PIC 9(5).
           05  L-DEFEATED          PIC 9(5).
           05  L-ESCAPED           PIC 9(5).
           05  L-KIA               PIC 9(5).
       01  L-EVENT                 PIC X(6).
       01  L-NEXT-MODE             PIC 9.
           88  M-HOMING            VALUE 1.
           88  M-PATROLLING        VALUE 2.
           88  M-ATTACKING         VALUE 3.
           88  M-DEFENDING         VALUE 4.
           88  M-RETREATING        VALUE 5.
       PROCEDURE DIVISION USING L-SHP L-EHP L-SEED L-STATS
                                L-EVENT L-NEXT-MODE.
           CALL 'ROLL-D6' USING BY REFERENCE L-SEED LS-DIE
           CALL 'HEAL' USING BY CONTENT LS-DIE BY REFERENCE L-SHP
           IF L-SHP = WS-FULL-SHP
               SET M-PATROLLING TO TRUE
           ELSE
               SET M-HOMING TO TRUE
           END-IF
           GOBACK.
       END PROGRAM HOMING.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. PATROLLING.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-SPAWN-ROLL           PIC 9 VALUE 6.
      * Breakable or outgunned means a health gap of at least this.
       01  WS-MARGIN               PIC 9 VALUE 3.
       LOCAL-STORAGE SECTION.
       01  LS-DIE                  PIC 9.
       LINKAGE SECTION.
       01  L-SHP                   PIC S9(3).
       01  L-EHP                   PIC 9(3).
       01  L-SEED                  PIC 9(10).
       01  L-STATS.
           05  L-ENCOUNTERS        PIC 9(5).
           05  L-DEFEATED          PIC 9(5).
           05  L-ESCAPED           PIC 9(5).
           05  L-KIA               PIC 9(5).
       01  L-EVENT                 PIC X(6).
           88  EV-SPAWN            VALUE 'SPAWN'.
       01  L-NEXT-MODE             PIC 9.
           88  M-HOMING            VALUE 1.
           88  M-PATROLLING        VALUE 2.
           88  M-ATTACKING         VALUE 3.
           88  M-DEFENDING         VALUE 4.
           88  M-RETREATING        VALUE 5.
       PROCEDURE DIVISION USING L-SHP L-EHP L-SEED L-STATS
                                L-EVENT L-NEXT-MODE.
           IF L-EHP = 0
               CALL 'ROLL-D6' USING BY REFERENCE L-SEED LS-DIE
               IF LS-DIE = WS-SPAWN-ROLL
                   PERFORM 3 TIMES
                       CALL 'ROLL-D6' USING BY REFERENCE L-SEED LS-DIE
                       ADD LS-DIE TO L-EHP
                   END-PERFORM
                   ADD 1 TO L-ENCOUNTERS
                   SET EV-SPAWN TO TRUE
               END-IF
           END-IF
           EVALUATE TRUE
               WHEN L-EHP = 0
                   SET M-PATROLLING TO TRUE
               WHEN L-SHP >= L-EHP + WS-MARGIN
                   SET M-ATTACKING TO TRUE
               WHEN L-SHP + WS-MARGIN <= L-EHP
                   SET M-RETREATING TO TRUE
               WHEN OTHER
                   SET M-DEFENDING TO TRUE
           END-EVALUATE
           GOBACK.
       END PROGRAM PATROLLING.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. ATTACKING.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-SOLDIER-NEEDS        PIC 9 VALUE 3.
       01  WS-ENEMY-NEEDS          PIC 9 VALUE 4.
       01  WS-HIGH-SHP             PIC 9(2) VALUE 14.
       LINKAGE SECTION.
       01  L-SHP                   PIC S9(3).
       01  L-EHP                   PIC 9(3).
       01  L-SEED                  PIC 9(10).
       01  L-STATS.
           05  L-ENCOUNTERS        PIC 9(5).
           05  L-DEFEATED          PIC 9(5).
           05  L-ESCAPED           PIC 9(5).
           05  L-KIA               PIC 9(5).
       01  L-EVENT                 PIC X(6).
           88  EV-KIA              VALUE 'KIA'.
       01  L-NEXT-MODE             PIC 9.
           88  M-HOMING            VALUE 1.
           88  M-PATROLLING        VALUE 2.
           88  M-ATTACKING         VALUE 3.
           88  M-DEFENDING         VALUE 4.
           88  M-RETREATING        VALUE 5.
       PROCEDURE DIVISION USING L-SHP L-EHP L-SEED L-STATS
                                L-EVENT L-NEXT-MODE.
           CALL 'COMBAT' USING BY CONTENT WS-SOLDIER-NEEDS
                                          WS-ENEMY-NEEDS
                               BY REFERENCE L-SHP L-EHP L-SEED
                                            L-STATS L-EVENT
           CALL 'KIA-CHECK' USING BY REFERENCE L-SHP L-EHP L-STATS
                                               L-EVENT L-NEXT-MODE
           IF EV-KIA
               GOBACK
           END-IF
           EVALUATE TRUE
               WHEN L-EHP = 0
                   SET M-PATROLLING TO TRUE
               WHEN L-SHP < WS-HIGH-SHP
                   SET M-DEFENDING TO TRUE
               WHEN OTHER
                   SET M-ATTACKING TO TRUE
           END-EVALUATE
           GOBACK.
       END PROGRAM ATTACKING.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. DEFENDING.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-SOLDIER-NEEDS        PIC 9 VALUE 4.
       01  WS-ENEMY-NEEDS          PIC 9 VALUE 5.
       01  WS-HEAL-AMOUNT          PIC 9 VALUE 1.
       01  WS-LOW-SHP              PIC 9(2) VALUE 6.
       LINKAGE SECTION.
       01  L-SHP                   PIC S9(3).
       01  L-EHP                   PIC 9(3).
       01  L-SEED                  PIC 9(10).
       01  L-STATS.
           05  L-ENCOUNTERS        PIC 9(5).
           05  L-DEFEATED          PIC 9(5).
           05  L-ESCAPED           PIC 9(5).
           05  L-KIA               PIC 9(5).
       01  L-EVENT                 PIC X(6).
           88  EV-KIA              VALUE 'KIA'.
       01  L-NEXT-MODE             PIC 9.
           88  M-HOMING            VALUE 1.
           88  M-PATROLLING        VALUE 2.
           88  M-ATTACKING         VALUE 3.
           88  M-DEFENDING         VALUE 4.
           88  M-RETREATING        VALUE 5.
       PROCEDURE DIVISION USING L-SHP L-EHP L-SEED L-STATS
                                L-EVENT L-NEXT-MODE.
           CALL 'COMBAT' USING BY CONTENT WS-SOLDIER-NEEDS
                                          WS-ENEMY-NEEDS
                               BY REFERENCE L-SHP L-EHP L-SEED
                                            L-STATS L-EVENT
           CALL 'KIA-CHECK' USING BY REFERENCE L-SHP L-EHP L-STATS
                                               L-EVENT L-NEXT-MODE
           IF EV-KIA
               GOBACK
           END-IF
           CALL 'HEAL' USING BY CONTENT WS-HEAL-AMOUNT
                             BY REFERENCE L-SHP
           EVALUATE TRUE
               WHEN L-EHP = 0
                   SET M-PATROLLING TO TRUE
               WHEN L-SHP <= WS-LOW-SHP
                   SET M-RETREATING TO TRUE
               WHEN OTHER
                   SET M-DEFENDING TO TRUE
           END-EVALUATE
           GOBACK.
       END PROGRAM DEFENDING.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. RETREATING.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-ESCAPE-NEEDS         PIC 9 VALUE 5.
      * Threshold 0: a retreating soldier does not attack.
       01  WS-SOLDIER-NEEDS        PIC 9 VALUE 0.
       01  WS-ENEMY-NEEDS          PIC 9 VALUE 5.
       01  WS-HEAL-AMOUNT          PIC 9 VALUE 2.
       01  WS-MARGIN               PIC 9 VALUE 3.
       LOCAL-STORAGE SECTION.
       01  LS-DIE                  PIC 9.
       LINKAGE SECTION.
       01  L-SHP                   PIC S9(3).
       01  L-EHP                   PIC 9(3).
       01  L-SEED                  PIC 9(10).
       01  L-STATS.
           05  L-ENCOUNTERS        PIC 9(5).
           05  L-DEFEATED          PIC 9(5).
           05  L-ESCAPED           PIC 9(5).
           05  L-KIA               PIC 9(5).
       01  L-EVENT                 PIC X(6).
           88  EV-ESCAPE           VALUE 'ESCAPE'.
           88  EV-KIA              VALUE 'KIA'.
       01  L-NEXT-MODE             PIC 9.
           88  M-HOMING            VALUE 1.
           88  M-PATROLLING        VALUE 2.
           88  M-ATTACKING         VALUE 3.
           88  M-DEFENDING         VALUE 4.
           88  M-RETREATING        VALUE 5.
       PROCEDURE DIVISION USING L-SHP L-EHP L-SEED L-STATS
                                L-EVENT L-NEXT-MODE.
           CALL 'ROLL-D6' USING BY REFERENCE L-SEED LS-DIE
           IF LS-DIE >= WS-ESCAPE-NEEDS
               MOVE 0 TO L-EHP
               ADD 1 TO L-ESCAPED
               SET EV-ESCAPE TO TRUE
           ELSE
               CALL 'COMBAT' USING BY CONTENT WS-SOLDIER-NEEDS
                                              WS-ENEMY-NEEDS
                                   BY REFERENCE L-SHP L-EHP L-SEED
                                                L-STATS L-EVENT
               CALL 'KIA-CHECK' USING BY REFERENCE L-SHP L-EHP L-STATS
                                                   L-EVENT L-NEXT-MODE
               IF EV-KIA
                   GOBACK
               END-IF
           END-IF
           CALL 'HEAL' USING BY CONTENT WS-HEAL-AMOUNT
                             BY REFERENCE L-SHP
           EVALUATE TRUE
               WHEN L-EHP = 0
                   SET M-HOMING TO TRUE
               WHEN L-SHP + WS-MARGIN > L-EHP
                   SET M-DEFENDING TO TRUE
               WHEN OTHER
                   SET M-RETREATING TO TRUE
           END-EVALUATE
           GOBACK.
       END PROGRAM RETREATING.
