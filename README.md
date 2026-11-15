# Soldier FSM in COBOL

Group project for COP 4020, Principles of Programming Languages. Every team writes the same program in a language drawn from a hat, and we drew COBOL.

The program simulates a soldier NPC that moves between five modes: HOMING, PATROLLING, ATTACKING, DEFENDING, and RETREATING. Each iteration it rolls dice, fights or heals, and picks its next mode from its own health and the enemy's. The dice come from a Park-Miller generator seeded from the input, so a given seed always produces the same run.

## Input and output

Input is two lines: a seed (1 to 2147483646) and the number of iterations (1 to 99999). Anything else prints `INVALID INPUT`.

An excerpt of the run for seed 1104 with 75 iterations (rows omitted):

```
 ITER  MODE        SHP  EHP  EVENT   NEXT
    1  HOMING       11    0  -       HOMING
    6  PATROLLING   20    8  SPAWN   ATTACKING
   10  DEFENDING    11    0  DEFEAT  PATROLLING
   75  HOMING       15    0  -       HOMING

SUMMARY
HOMING           9
PATROLLING      37
ENCOUNTERS       7
KIA              1
```

SHP and EHP are the soldier's and the enemy's health after the iteration. The summary counts iterations spent in each mode, then enemies met, defeated, and escaped, and times the soldier was killed. The full run is in `tests/expected_1104_75.txt`.

## Running it

On OnlineGDB, set the language to Cobol, paste `main.cob`, put the two input lines in the input tab (set to Text), and press Run.

Locally, with Nix:

```sh
nix-shell
make                              # lint, build, test
printf '1104\n75\n' | bin/main
```

## How the code is organized

Everything is in `main.cob`, in fixed format. The course rules ban global variables, and in COBOL every paragraph of a program can see all of its WORKING-STORAGE. So each subprogram is a separate program in the same file, and data reaches it only through `CALL ... USING` and its `LINKAGE SECTION`.

| Program | Job |
|---|---|
| `SOLDIER` | Reads input, runs the loop, picks the mode program, prints each line and the summary |
| `READ-INT` | Reads one line and validates it as a whole number in range |
| `ROLL-D6` | Advances the seed and returns a die from 1 to 6 |
| `HEAL` | Adds health, capped at 20 |
| `COMBAT` | One exchange of blows, shared by the three fighting modes |
| `KIA-CHECK` | Resets a soldier whose health reached 0 and sends it to HOMING |
| `HOMING`, `PATROLLING`, `ATTACKING`, `DEFENDING`, `RETREATING` | One program per mode, each returning the next mode |

A few COBOL details shape the code:

- COBOL has no enumeration type, so a mode is a `PIC 9` item with level-88 condition names such as `M-HOMING`.
- A called program has no return value. The die and the next mode come back through a `BY REFERENCE` parameter.
- `COMBAT` takes its two hit thresholds `BY CONTENT` (a copy) and updates health and the seed `BY REFERENCE`.
- `16807 * seed` needs 14 digits, so `ROLL-D6` holds the product in a `PIC 9(15)` item. A smaller item drops the high digits without an error.

## Checks

`make lint` compiles with every GnuCOBOL warning on and treats warnings as errors. `make test` compares the seed 1104 run to the expected output and feeds the program twelve invalid inputs.

The program gives the same output on GnuCOBOL 2.2, 3.1.2, and 3.2, and on OnlineGDB.
