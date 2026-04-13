       IDENTIFICATION DIVISION.
       PROGRAM-ID. Hangman.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01 WORD-LIST.
          05 WORDSS OCCURS 20 TIMES PIC X(10).

       01 SECRET-WORD         PIC X(10) VALUE SPACES.
       01 DISPLAY-WORD        PIC X(10) VALUE SPACES.
       01 GUESSED-LETTER      PIC X     VALUE SPACES.
       01 WRONG-GUESSES       PIC 9     VALUE 0.
       01 LETTER-FOUND        PIC X     VALUE 'N'.
       01 WORD-COMPLETE       PIC X     VALUE 'N'.
       01 WORD-INDEX          PIC 99    VALUE 0.
       01 LOOP-INDEX          PIC 99    VALUE 0.
       01 GAME-OVER           PIC X     VALUE 'N'.

       PROCEDURE DIVISION.
       MAIN-PARA.
           PERFORM INIT-WORDS
           PERFORM PICK-WORD
           PERFORM INIT-DISPLAY
           DISPLAY "====== HANGMAN ======"
           PERFORM UNTIL GAME-OVER = 'Y'
               DISPLAY " "
               DISPLAY "Word: " DISPLAY-WORD
               DISPLAY "Wrong guesses: " WRONG-GUESSES " of 6"
               DISPLAY "Guess a letter: " WITH NO ADVANCING
               ACCEPT GUESSED-LETTER
               PERFORM CHECK-LETTER
               PERFORM CHECK-WIN
               PERFORM CHECK-LOSE
           END-PERFORM
           STOP RUN.

       INIT-WORDS.
           MOVE 'TONGUE    ' TO WORDSS(1)
           MOVE 'PARADISE  ' TO WORDSS(2)
           MOVE 'FREEDOM   ' TO WORDSS(3)
           MOVE 'ENGLAND   ' TO WORDSS(4)
           MOVE 'JUNGLE    ' TO WORDSS(5)
           MOVE 'STARSHIP  ' TO WORDSS(6)
           MOVE 'GRANDMA   ' TO WORDSS(7)
           MOVE 'CHURCH    ' TO WORDSS(8)
           MOVE 'VOLCANO   ' TO WORDSS(9)
           MOVE 'PANTHER   ' TO WORDSS(10)
           MOVE 'TRAVEL    ' TO WORDSS(11)
           MOVE 'CONTEST   ' TO WORDSS(12)
           MOVE 'SWEDEN    ' TO WORDSS(13)
           MOVE 'MUSTARD   ' TO WORDSS(14)
           MOVE 'FRANCE    ' TO WORDSS(15)
           MOVE 'CARROT    ' TO WORDSS(16)
           MOVE 'TOMATO    ' TO WORDSS(17)
           MOVE 'FREEDOM   ' TO WORDSS(18)
           MOVE 'CACTUS    ' TO WORDSS(19)
           MOVE 'TEACHER   ' TO WORDSS(20).

       PICK-WORD.
           COMPUTE WORD-INDEX = FUNCTION MOD(
               FUNCTION RANDOM(FUNCTION CURRENT-DATE), 20) + 1
           MOVE WORDSS(WORD-INDEX) TO SECRET-WORD.

       INIT-DISPLAY.
           PERFORM VARYING LOOP-INDEX FROM 1 BY 1
               UNTIL LOOP-INDEX > 10
               IF SECRET-WORD(LOOP-INDEX:1) = ' '
                   MOVE ' ' TO DISPLAY-WORD(LOOP-INDEX:1)
               ELSE
                   MOVE '_' TO DISPLAY-WORD(LOOP-INDEX:1)
               END-IF
           END-PERFORM.

       CHECK-LETTER.
           MOVE 'N' TO LETTER-FOUND
           PERFORM VARYING LOOP-INDEX FROM 1 BY 1
               UNTIL LOOP-INDEX > 10
               IF SECRET-WORD(LOOP-INDEX:1) =
                  FUNCTION UPPER-CASE(GUESSED-LETTER)
                   MOVE FUNCTION UPPER-CASE(GUESSED-LETTER)
                       TO DISPLAY-WORD(LOOP-INDEX:1)
                   MOVE 'Y' TO LETTER-FOUND
               END-IF
           END-PERFORM
           IF LETTER-FOUND = 'N'
               ADD 1 TO WRONG-GUESSES
               DISPLAY "Wrong letter!"
           ELSE
               DISPLAY "Good guess!"
           END-IF.

       CHECK-WIN.
           MOVE 'Y' TO WORD-COMPLETE
           PERFORM VARYING LOOP-INDEX FROM 1 BY 1
               UNTIL LOOP-INDEX > 10
               IF DISPLAY-WORD(LOOP-INDEX:1) = '_'
                   MOVE 'N' TO WORD-COMPLETE
               END-IF
           END-PERFORM
           IF WORD-COMPLETE = 'Y'
               DISPLAY "*** YOU WIN! The word was: " SECRET-WORD
               MOVE 'Y' TO GAME-OVER
           END-IF.

       CHECK-LOSE.
           IF WRONG-GUESSES >= 6 AND GAME-OVER = 'N'
               DISPLAY "*** GAME OVER! The word was: " SECRET-WORD
               MOVE 'Y' TO GAME-OVER
           END-IF.
