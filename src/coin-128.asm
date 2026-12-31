; COIN-128: Coin-128 Forth for the Commodore-128
;
; vim: set ft=asm_ca65:
;-----------------------------------------------------------------------------
.include "opcodes.inc"      ; 6502 assembly language opcodes
.include "c128.inc"         ; cc65 definitions [origin: Elite128]
.include "c128-defs.inc"    ; More definitions for the C128
.include "coin-defs.inc"    ; Coin-128 Forth definitions & macros

.setcpu "6502"
.feature string_escapes

; Constants
.define APP_TITLE   "coin-128 forth"
.define APP_VERSION "0.1"

;-----------------------------------------------------------------------------
.macro push_word addr
    dex
    lda #>(addr)
    sta PSTACK,X
    dex
    lda #<(addr)
    sta PSTACK,X
.endmacro

.macro exec_word addr
    push_word addr
    jmp execute
.endmacro

;-----------------------------------------------------------------------------
.org $1C01                  ; ML starts after quick BASIC loader
.segment "STARTUP"
.segment "INIT"
.segment "CODE"

basic_2:                    ; Small BASIC launcher
    .word basic_4, 2        ; Point to next BASIC line
    .byte BT_REM, .concat(" ", APP_TITLE), $00
basic_4:
    BASIC_SYS_TO_END = 13   ; Hard-code last BASIC line len (1-pass assembler)
    .word basic_end, 4      ; Last line points to null BASIC line
    .byte BT_SYS, .sprintf(" %d", (basic_4 + BASIC_SYS_TO_END)), $00
basic_end:
    .byte $00, $00          ; BASIC_SYS_TO_END covers these NULLs

;-----------------------------------------------------------------------------
; TODO: we are hanging out behind the BASIC stub for now. The kernel will
; move once we have a kernel to move and a memory layout to move it to.
main:
    cld                     ; No BCD operations at all
    cprintln welcome
    jsr CROUT
    cprintln silliness1
    tsx                     ; Fix the RSTACK TOP to keep everything so far
    stx RRESET              ; Store the RSTACK-RESET cap for (RESET)
;-----------------------------------------------------------------------------
; TODO: Fill in skeletal words & move into the main vocabulary
cold:
    ; EMPTY-BUFFERS...      ; TODO: Set up for disk usage
    ; ORIG...               ; TODO: Set up memory
    store_w w9999,VOCLINK   ; Set FORTH vocabulary linkage
    store_w voc_end,DP      ; Init user vocabulary word pointer
    jmp abort_recover       ; TODO: COLD & ABORT should be proper words
abort:
    ; FORTH...              ; TODO: Select FORTH trunk vocabulary
    ; DEFINITIONS...        ; TODO: Set CURRENT to CONTEXT
    .word abort             ; TODO: ABORT should be a proper word
abort_recover:
    ldx #$00                ; X: Empty PSTACK
    stx STATE               ; (Re)start in interpret mode
abort_loop:
    lda #<(abort)           ; Re-queue ABORT as hacked previous "word"
    sta IP
    lda #>(abort)
    sta IP+1
    exec_word quit
    jmp abort_loop
abort_error:
    zprintln_i Z
    jmp abort_recover

;-----------------------------------------------------------------------------
;
; PUSH/PUT: parameter stack operations
;
push:                       ; PSTACK uses page 1300, grows from the top, down
    dex
    dex
put:
    sta PSTACK+1,X          ; Hi byte from A
    pla                     ; Lo byte from R-stack
    sta PSTACK,X
    jmp next
;
; ENTER is common across all colon definitions:
;   push IP
;   IP := W + sizeof(`JMP enter`)
;   continue @ (W)
enter:                      ; Common entry for all colon defs
    lda IP
    pha                     ; Stack BACKWARDS [__:LO] to combine ADD/PUSH
    lda IP+1
    pha                     ; Stack BACKWARDS [HI:lo]
    clc                     ; Set IP <- first WORD address
    lda W                   ; W points to JMP ENTER in the current word
    adc #$03                ; skip past the JMP instruction
    sta IP
    lda W+1
    adc #$00
    sta IP+1
    jmp next                ; Execute DTC
;
; EXIT represents the semicolon for all word definitions:
;   pop IP
exit:                       ; Terminate forth word thread
    pla
    sta IP+1                ; Remove from RSTACK BACKWARDS [HI:lo] (see: ENTER)
    pla
    sta IP                  ; Remove from RSTACK BACKWARDS [__:LO]
;
; NEXT is the address interpreter that moves from machine-level word to word:
;   W := (IP)
;   IP++
;   continue @ (W)
; Note: IP is INVARIANT: IP always points at the NEXT thread cell to execute.
;       Inline args (LIT, BRANCH, ...) are therefore found at (IP).
next:
    ldy #$00                ; Set W <- (IP)
    lda (IP),Y
    sta W
    iny
    lda (IP),Y
    sta W+1
    inc_wptr IP             ; Set IP <- next word
    jmp (W)                 ; Execute DTC
;-----------------------------------------------------------------------------
.rodata

welcome:        cstring .concat(APP_TITLE, " v", APP_VERSION)
line_ok:        cstring " ok"
silliness1:     cstring "forth? maybe zeroth..."
silliness2:     cstring "we don't do much yet!"

error:          .asciiz "error!"
e_overflow:     .asciiz "stack overflow!"
e_underflow:    .asciiz "stack underflow!"


;-----------------------------------------------------------------------------
; Forth vocabulary:
; Word tags "L9999" refer to fig6502.
; @ref https://github.com/jefftranter/6502/blob/master/asm/fig-forth/fig6502.asm
orig:
w0000:                      ; VOCABULARY START (end of reverse search)
;NUL_WORD ""                ; ------------------------------------------------
    .byte WPRCBIT|1, $00    ; <NUL> ( -- )      \ EOL: count=1, word=""
    .word $0000             ; Null link ends (FIND) search
    jmp exit

FORTH_WORD "bye"            ; ------------------------------------------------
bye:                        ; ( -- )
    jsr CROUT
    cprintln silliness2
    jsr CROUT
    jmp JSOFTRESET

FORTH_WORD "ok"             ; ------------------------------------------------
ok:                         ; OK ( -- )
    jmp next                ; No-op to facilitate reentering a previous line

FORTH_WORD "(ok)"           ; ------------------------------------------------
p_ok_p:                     ; (OK) ( -- )
    lda STATE               ; Don't print OK in compile mode
    bne p_ok_p_done
    cprint line_ok
p_ok_p_done:
    jsr CROUT
    jmp next

FORTH_WORD ".s"             ; ------------------------------------------------
dot_s:                      ; .S (_ -- _)
    stx W                   ; We need XSAVE for stack/print exchange, so use W
    ldx #$00                ; Start as if the PSTACK were empty
dot_s_loop:
    cpx W                   ; Real value of PSP (X) ?
    beq dot_s_done
    dex
    dex
    jsr dot_sub
    dex                     ; Unpop the printed value on the PSTACK
    dex
    jmp dot_s_loop
dot_s_done:
    ldx W                   ; Restore real PSP (X) value
    jmp next

FORTH_WORD "lit"            ; --------------------------------------------L22-
lit:                        ; LIT ( -- n)
    ldy #$00                ; IP is pointing at the literal, grab it
    lda (IP),Y              ; Lo byte
    pha
    iny
    lda (IP),Y              ; Hi byte
    pha                     ; Temporarily push HI byte to free A
    inc_wptr IP             ; Advance IP past the literal
    pla                     ; Pull HI byte back to A where we need it for PUSH
    jmp push

FORTH_WORD "execute"        ; --------------------------------------------L75-
execute:                    ; EXECUTE (a -- )
    lda PSTACK,X            ; Lo byte of CFA
    sta W
    lda PSTACK+1,X          ; Hi byte of CFA
    sta W+1
    inx                     ; Pop PSTACK
    inx
    jmp (W)                 ; Call word pulled from PSTACK directly

FORTH_WORD "branch"         ; --------------------------------------------L89-
branch:                     ; BRANCH ( -- )
    ldy #$00
    lda (IP),Y              ; Push *IP[LO]
    pha
    iny
    lda (IP),Y              ; IP[HI] := *IP[HI]
    sta IP+1
    pla                     ; Pull IP[LO]
    sta IP
    jmp next

FORTH_WORD "0branch"        ; -------------------------------------------L107-
z_branch:                   ; 0BRANCH ( n -- )
    lda PSTACK,X            ; No branch when TOS[LO] is non-zero
    bne z_branch_skip
    lda PSTACK+1,X          ; No branch when TOS[HI] is non-zero
    bne z_branch_skip
    inx                     ; DROP zero sentinel from PSTACK
    inx
    jmp branch
z_branch_skip:
    inc_wptr IP             ; Step IP past the inline target
    jmp pop

FORTH_WORD "(state-exec)"   ; ------------------------------------------------
p_state_exec_p:             ; (STATE-EXEC) ( a -- )     \ 'word
                            ;              ( n a -- )   \ num 'number
    lda PSTACK,X            ; Check: is TOS the `number` sentinel?
    cmp #<(number)
    bne p_state_exec_word
    lda PSTACK+1,X
    cmp #>(number)
    bne p_state_exec_word
p_state_exec_num:
    inx                     ; pop 'number sentinel, TOS is now WORD address
    inx                     ;
    jsr number_sub          ; Interpret: convert in place, #word -> n on TOS
    lda STATE
    bne p_state_exec_comp_num
    jmp next
p_state_exec_comp_num:
    ldy #$00                ; Compile address of LIT to HERE
    store_iy_w lit,DP
    inc_wptr DP
    jmp comma               ; Compile value and pop it
p_state_exec_comp_word:
    ldy #$00
    lda (VOCSEEK),Y         ; Load count byte of matched word
    and #WPRCBIT            ; Check IMMEDIATE bit
    bne p_state_exec_exec   ; Set: execute IMMEDIATE word in compile mode
    jmp comma               ; Not immediate: compile CFA into thread
p_state_exec_word:
    lda STATE               ; Word found: TOS is CFA
    bne p_state_exec_comp_word
p_state_exec_exec:
    jmp execute

FORTH_WORD "(find)"         ; -------------------------------------------L243-
p_find_p:                   ; (FIND) (a -- a)       \ cword -> 'word
                            ;        (a -- a a)     \ #word -> #word 'number
    init_vocseek            ; Initialize dictionary seek pointer
                            ; TODO: Check: if a != W => CMOVE to WORD
p_find_p_word:
    ldy #$00
    lda (VOCSEEK),Y         ; Load count byte
    and #WLENMSK            ; Remove precedence bit
    sta COUNT               ; Save length for offset
    beq p_find_p_nope       ; Zero-length word; start|end of dictionary
    cmp WORD                ; Check word length to avoid partials matching
    bne p_find_p_nope       ; Dictionary & intepreted word lengths do NOT match
    tay                     ; Y <- char count for word candidate
p_find_p_char:
    lda (VOCSEEK),Y         ; Load next char (working backwards)
    cmp WORD,Y              ; Test char against WORD buffer
    bne p_find_p_nope
    dey
    beq p_find_p_match      ; No more chars to test (0th is the count)
    jmp p_find_p_char
p_find_p_nope:
    ldy COUNT               ; Get offset to link to previous word
    iny                     ; Offset = count byte + word length
    iny                     ; Start with hi-byte
    lda (VOCSEEK),Y         ; Only check hi-byte (no ZP dictionary)
    beq p_find_p_number
    pha                     ; Note hi-byte of next word
    dey
    lda (VOCSEEK),Y         ; Grab lo-byte of next word
    sta VOCSEEK             ; Store it for previous word
    pla                     ; Pull hi-byte again
    sta VOCSEEK+1           ; Store it for previous word
    jmp p_find_p_word
p_find_p_match:
    clc
    lda COUNT
    adc #WORDOFF+1          ; Word char count + length + link will never carry
    adc VOCSEEK             ; Calc lo byte offset to dictionary word CFA
    pha
    lda #$00                ; Calc hi byte of dictionary word CFA
    adc VOCSEEK+1
    jmp put                 ; PSTACK, in place: word-string => word-exec
p_find_p_number:
    lda #<(number)
    pha
    lda #>(number)
    jmp push


FORTH_WORD "ascii"          ; -------------------------------------------L337-
ascii:                      ; ASCII x ( -- c)
    jmp enter
    .word bl
    .word word
    .word ascii_word
    .word exit
ascii_word:
    lda WORD+1              ; Skip word length & grab first char
    pha                     ; Lo byte is char
    lda #$00                ; Hi byte is always zero for ASCII char
    jmp put                 ; Replace WORD pointer on stack with ASCII char

FORTH_WORD "emit"           ; -------------------------------------------L337-
emit:                       ; EMIT (c -- )
    lda PSTACK,X            ; Lo byte to A (ignore Hi byte for a char)
    inx                     ; Pop from stack
    inx
    jsr JBSOUT              ; Print the character
    jmp next

FORTH_WORD "cmove"          ; -------------------------------------------L365-
cmove:                      ; CMOVE (a1 a2 u -- )
    jsr cmove_init          ; Z := a1 (not popped); W := a2; Y = count
    sty COUNT
    ldy #$00                ; Copy from 0..COUNT-1
cmove_loop:
    cpy COUNT
    beq cmove_done
    lda (Z),y               ; Copy (Z) into (W)
    sta (W),y
    iny
    jmp cmove_loop
cmove_done:
    jmp pop                 ; Pop a1
cmove_init:
    ldy PSTACK,X            ; Byte count: 256 (lower) byte max
    inx                     ; Pop u
    inx
    lda PSTACK,X
    sta W
    inx                     ; Half-pop a2 (lo)
    lda PSTACK,X
    sta W+1
    inx                     ; Half-pop a2 (hi)
    lda PSTACK,X
    sta Z
    lda PSTACK+1,X
    sta Z+1
    rts

FORTH_WORD "cmove>"         ; -------------------------------------------L365-
cmove_up:                   ; CMOVE> (a1 a2 u -- )
    jsr cmove_init          ; Z := a1 (not popped); W := a2; Y = count
cmove_up_loop:
    dey                     ; Start at index count-1
    lda (Z),y               ; Copy (Z) into (W)
    sta (W),y
    cpy #$00                ; Copied last byte?
    bne cmove_up_loop
    jmp pop                 ; Pop a1

FORTH_WORD ">r"             ; -------------------------------------------L563-
to_r:                       ; >R (n -- )
    lda PSTACK,X            ; Transfer LO byte
    pha
    lda PSTACK+1,X          ; Transfer HI byte
    pha
    jmp pop

FORTH_WORD "r>"             ; -------------------------------------------L577-
r_from:                     ; >R ( -- n)
    pla                     ; Prep HI byte
    jmp push                ; Push takes LO byte from RSTACK

FORTH_WORD "+"              ; -------------------------------------------L632-
plus:                       ; + (n1 n2 -- sum)
                            ; NOTE: consider check for two+ items on stack
    clc
    lda PSTACK,X            ; Lo byte of TOP
    adc PSTACK+2,X          ; Lo byte of TOP-1
    sta PSTACK+2,X
    lda PSTACK+1,X          ; Hi byte of TOP
    adc PSTACK+3,X          ; Hi byte of TOP-1
    sta PSTACK+3,X
    jmp pop                 ; Result in TOP-1...drop TOP

FORTH_WORD "-"              ; -------------------------------------------L670-
minus:                      ; - (n1 n2 -- diff)
                            ; NOTE: consider check for two+ items on stack
    sec
    lda PSTACK+2,X          ; Lo byte of TOP-1
    sbc PSTACK,X            ; Lo byte of TOP
    sta PSTACK+2,X
    lda PSTACK+3,X          ; Hi byte of TOP-1
    sbc PSTACK+1,X          ; Hi byte of TOP
    sta PSTACK+3,X
    jmp pop                 ; Result in TOP-1...drop TOP

FORTH_WORD "over"           ; ------------------------------------------------
over:                       ; OVER (n1 n2 -- n1 n2 n1)
    lda PSTACK+2,X
    pha
    lda PSTACK+3,X
    jmp push

FORTH_WORD "drop"           ; ------------------------------------------------
drop:                       ; DROP (n -- )
pop:                        ; TODO: move to poptwo/pop in (do) W0185
    inx
    inx
    jmp next

FORTH_WORD "swap"           ; ------------------------------------------------
swap:                       ; PSTACK [1300..|TOP=0|1|2|3|..13fe:13ff]
                            ; NOTE: a ZP stack would allow us to save ops using
                            ;       ldy/sty instead of pha/pla for byte 3 -> 1.
    lda PSTACK+2,X          ; PUT prep: 2 -> RSTACK -> 0
    pha
    lda PSTACK+3,X          ; PUT prep: 3 -> RSTACK
    pha
    lda PSTACK,X            ; Move 0 -> 2
    sta PSTACK+2,X
    lda PSTACK+1,X          ; Move 1 -> 3
    sta PSTACK+3,X
    pla                     ; PUT prep:      RSTACK -> 1
    jmp put

FORTH_WORD "dup"            ; ------------------------------------------------
dup:                        ; DUP (n -- n n)
    lda PSTACK,X            ; PSTACK [1300..|TOP=0|1|......13fe:13ff]
    pha
    lda PSTACK+1,X
    jmp push

FORTH_WORD "@"              ; -------------------------------------------L773-
fetch:                      ; @ (a -- n)
    jsr pop_addr_w          ; Use W as target address pointer
    ldy #$00                ; Lo byte goes on the RSTACK
    lda (W),Y
    pha
    iny                     ; Hi byte in accumulator
    lda (W),Y
    jmp push
pop_addr_w:
    lda PSTACK,X            ; Lo byte of target address
    sta W
    inx
    lda PSTACK,X            ; Hi byte of target address
    sta W+1
    inx
    rts

FORTH_WORD "c@"             ; -------------------------------------------L787-
c_fetch:                    ; C@ (a -- b)
    jsr pop_addr_w          ; Use W as target address pointer
    ldy #$00                ; Load lo byte
    lda (W),Y
    pha
    tya                     ; Hi byte is always 00
    jmp push

FORTH_WORD "!"              ; -------------------------------------------L798-
store:                      ; ! (n a -- )
    jsr pop_addr_w          ; Use W as target address pointer
    lda PSTACK+1,X          ; Hi byte of value at TOS
    ldy #$01
    sta (W),Y
store_lo_iw:
    lda PSTACK,X            ; Lo byte of value at TOS
    ldy #$00
    sta (W),Y
    jmp drop                ; Pop lo byte of value off PSTACK

FORTH_WORD "c!"             ; -------------------------------------------L813-
c_store:                    ; C! (b a -- )
    jsr pop_addr_w          ; Use W as target address pointer
    jmp store_lo_iw

FORTH_WORD ":"              ; -------------------------------------------L823-
colon:                      ; : xxx ( -- )
    jmp enter
    .word create            ; reads name [xxx] & builds header w/ JMP constant
    .word colon_patch       ; patch CFA: constant->enter, retract DP by 2
    .word right_bracket     ; enter compile mode
    .word exit
colon_patch:                ; ( -- ) patch create'd CFA for colon definition
    sec
    lda DP
    sbc #$05
    sta Z                   ; Z = CFA lo = DP - 5
    lda DP+1
    sbc #$00
    sta Z+1                 ; Z+1 = CFA hi
    ldy #$01
    store_iy_w enter,Z      ; After JMP; patch enterLO enterHi
    dec_wptr DP             ; Retract DP past constant value slot
    jmp next

FORTH_WORD_IMM ";"          ; -------------------------------------------L853-
semicolon:                  ; ; ( -- )
    jmp enter
    .word semi_exit         ; compile exit into current thread
    .word left_bracket      ; return to interpret mode
    .word exit              ; exit semicolon's own thread
semi_exit:                  ; ( -- ) compile address of exit into thread
    ldy #$00
    store_iy_w exit,DP
    inc_wptr DP
    jmp next

FORTH_WORD "constant"       ; ------------------------------------------------
constant:
    ldy #$03                ; IP is at code past link, offset by `jmp constant`
    lda (W),Y
    pha
    iny
    lda (W),Y
    jmp push

FORTH_WORD "0"              ; ------------------------------------------------
zero:                       ; 0 ( -- 0000)
    jmp constant
    .word 0

FORTH_WORD "1"              ; ------------------------------------------------
one:                        ; 1 ( -- 0001)
    jmp constant
    .word 1

FORTH_WORD "2"              ; ------------------------------------------------
two:                        ; 2 ( -- 0002)
    jmp constant
    .word 2

FORTH_WORD "3"              ; ------------------------------------------------
three:                      ; 3 ( -- 0003)
    jmp constant
    .word 3

FORTH_WORD "bl"             ; -------------------------------------------L952-
bl:                         ; BL ( -- ' ')
    jmp constant
    .word ' '

FORTH_WORD "tib"            ; ------------------------------------------L1010-
tib:                        ; tib ( -- a)
    jmp constant
    .word TIB

FORTH_WORD "dp"             ; ------------------------------------------L1042-
dp:                         ; DP ( -- a)
    jmp constant
    .word DP

FORTH_WORD "state"          ; ------------------------------------------L1114-
state:                      ; state ( -- a)
    jmp constant
    .word STATE

FORTH_WORD "1+"             ; ------------------------------------------L1170-
one_plus:                   ; 1+ (n -- n+1)
    jmp enter
    .word one
    .word plus
    .word exit

FORTH_WORD "1-"             ; ------------------------------------------------
one_minus:                  ; 1- (n -- n-1)
    jmp enter
    .word one
    .word minus
    .word exit

FORTH_WORD "2*"             ; ------------------------------------------------
two_times:                  ; 1+ (n -- n*2)
    asl PSTACK,X
    rol PSTACK+1,X
    jmp next

FORTH_WORD "here"           ; ------------------------------------------L1190-
here:                       ; HERE ( -- a)
    jmp enter
    .word dp
    .word fetch
    .word exit

FORTH_WORD "rot"            ; ------------------------------------------L1274-
rot:                        ; ROT (n1 n2 n3 -- n2 n3 n1)
    jmp enter
    .word to_r
    .word swap
    .word r_from
    .word swap
    .word exit

FORTH_WORD ","              ; ------------------------------------------L1280-
comma:                      ; , (n -- ) compile n at HERE
    ldy #$00
    lda PSTACK,X
    sta (DP),Y
    iny
    lda PSTACK+1,X
    sta (DP),Y
    inc_wptr DP
    jmp pop

FORTH_WORD_IMM "["          ; ------------------------------------------L1495-
left_bracket:               ; [ ( -- )
    lda #$00
    sta STATE
    jmp next

FORTH_WORD "]"              ; ------------------------------------------L1507-
right_bracket:              ; ] ( -- )
    lda #$01
    sta STATE
    jmp next

FORTH_WORD ".\""            ; ------------------------------------------L1701-
dot_q:                      ; ." x1 x2 ... " ( -- )
    ldy TOIN                ; Y <- offset in inout buffer
    lda TIB,Y               ; Char after ." word
    beq dot_q_done          ; End of line <NUL>? No printing & no TOIN advance
    iny                     ; Skip separating blank after ."
dot_q_loop:
    lda TIB,Y               ; Grab next char
    beq dot_q_end           ; End of line <NUL>
    cmp #C_DQUOTE           ; End of printed text?
    beq dot_q_inc_end
    jsr JBSOUT
    iny
    jmp dot_q_loop
dot_q_inc_end:
    iny                     ; Skip to the next char after quote (no print)
dot_q_end:
    sty TOIN                ; Record input offset at char just past text
dot_q_done:
    jmp next

FORTH_WORD "query"          ; ------------------------------------------L1788-
query:                      ; QUERY ( -- )
    ldy #$00
query_loop:
    jsr JBASIN              ; Kernal: next char of the edited screen line
    cmp #C_RETURN           ; End of line?
    beq query_done
    sta TIB,Y
    iny
    cpy #MAXLINE            ; TODO: we probably want an error, not truncation
    bcc query_loop
query_done:
    lda #$00
    sta QTSW                ; Force C128 quote mode off
    sta TIB,Y               ; NUL-terminate line entry
    sta TOIN                ; Reset TIB offset
    lda #C_CRSR_R           ; Make space before processing word(s)
    jsr JBSOUT              ; ..as JBASIN will leave cursor on last character
    jsr JBSOUT
    jmp next


FORTH_WORD "word"           ; ------------------------------------------L1902-
word:                       ; WORD (c -- a)
    lda #$00                ; Initialize word length
    sta WORD
    lda PSTACK,X            ; Store word separator
    sta WEND                ; Save space|other
    stx XSAVE
    ldx #$00                ; X holds word length
    ldy TOIN                ; Start at current offset into TIB (BUF)
word_start:
    lda TIB,Y               ; Skip preliminary delimiters until FIRST char
    beq word_eol            ; First char is NUL? End of current line
    cmp WEND
    bne word_char
    iny
    jmp word_start
word_char:
    sta WORD+1,X            ; Store the char, skipping the count byte
    cmp WEND                ; Got a char, was it our delimiter?
    beq word_done
    cmp #$00                ; Was the char the end of the line (NUL)?
    beq word_done
    inx                     ; Include this char in word length
    iny                     ; Advance to next character in input buffer
    cpx #MAXWORD+1          ; Past single-word buffer? (allowing separator)
    bcs word_error
    lda TIB,Y               ; Get NEXT char from current input file
    jmp word_char
word_eol:
    inx                     ; NUL word: length = 1
    sta WORD+1              ;           chars  = ""
word_done:
    stx WORD                ; First byte of word buffer is word's char count
    sty TOIN                ; Set TIB offset for the next word on this line
    ldx XSAVE
    lda #<(WORD)            ; Replace separator with WORD pointer on PSTACK
    sta PSTACK,X
    lda #>(WORD)            ; Hi byte replaced in current PSTACK frame
    sta PSTACK+1,X
    jmp next                ; End of good path
word_error:
    store_w error,Z         ; Present an error message for the user
    jmp abort_error         ; Clear stacks, force interpret mode

FORTH_WORD "number"         ; ------------------------------------------L2007-
number:                     ; NUMBER (a -- n)
    jsr number_sub
    jmp next
number_sub:                 ; Subroutine: INPPTR counted #string -> n on PSTACK
    lda PSTACK,X            ; Store pointer to the number candidate in INPPTR
    sta INPPTR              ; Lo byte of text pointer
    lda PSTACK+1,X
    sta INPPTR+1            ; Hi byte of text pointer
    lda #$00                ; Init #char-to-nybble buffer (for shorter input)
    sta number_buff+1
    sta number_buff+2
    sta number_buff+3
    sta number_buff+4
    tay                     ; Y = 0 (index of count byte in the #string)
    lda (INPPTR),Y          ; Grab number of chars in number string
    tay                     ; Y = char offset (start at end & move backwards)
    stx XSAVE               ; Borrow X as dest index during validation
    ldx #4                  ; X = dest index, right-aligning into buffer [#1..4]
number_check_loop:
    lda (INPPTR),Y
    cmp #'0'                ; Bad ASCII digit < 0 ?
    bcc word_error
    cmp #'f'+1              ; Bad ASCII digit > F ?
    bcs word_error
    cmp #'9'+1              ; Good ASCII digit <= 9 ?
    bcc number_strip
    cmp #'a'                ; Bad ASCII digit < A ?
    bcc word_error
    adc #$08                ; Good ASCII digit A..F: add 8 + carry
number_strip:
    and #$0F                ; Strip off high nybble of ASCII
    sta number_buff,x       ; Store right-aligned (X: 4 down to 1)
    dex
    dey
    bne number_check_loop
number_hex2bin:
    ldx XSAVE               ; Restore PSTACK pointer
    ldy #$04                ; Always produce 16-bit num (leading zeros pre-set)
number_hex2bin_loop:
    lda number_buff-1,Y     ; Load stripped-ASCII hi nybble
    asl                     ; Shift into high nybble of A
    asl
    asl
    asl
    clc                     ; Add in stripped-ASCII lo nybble
    adc number_buff,Y
    sta PSTACK,X
    dey
    dey
    beq number_done
    inx                     ; Half-un-push PSP for hi nybble
    jmp number_hex2bin_loop
number_done:
    dex                     ; Half-push PSP so number is on top of PSTACK
    rts
number_buff:                ; TODO: handle >4 digit errors with BASE
    .byte $04, $00, $00, $00, $00

FORTH_WORD "?stack"         ; ------------------------------------------L2248-
q_stack:                    ; ?STACK ( -- )
    cpx #$00                ; Empty stack?
    beq q_stack_ok
    cpx #PSP_OVER           ; Below the overflow band?
    bcc q_stack_under       ; ..they popped past empty
    cpx #PSP_FULL           ; Below the lowest valid X?
    bcc q_stack_over        ; ..they pushed past full
q_stack_ok:
    jmp next
q_stack_under:
    store_w e_underflow,Z
    jmp abort_error
q_stack_over:
    store_w e_overflow,Z
    jmp abort_error

FORTH_WORD "create"         ; ------------------------------------------L2269-
create:                     ; CREATE xxx ( -- )
    jmp enter               ; xxx: ( -- a)
    .word bl                ;
    .word word              ; PSTACK [..|WORD] after reading xxx
    .word here              ; PSTACK [..|WORD|DP]
    .word create_fetch_len  ; PSTACK [..|WORD|DP|count]
    .word one_plus          ; PSTACK [..|WORD|DP|count+1] (include count byte)
    .word cmove_up          ; (DP) <- count|word
    .word create_link
    .word exit
create_fetch_len:
    lda WORD                ; Push count byte onto PSTACK
    pha
    lda #$00
    jmp push
create_link:
    ldy #$00                ; Load word count
    lda (DP),Y
    tay
    iny                     ; Offset length+1 to include count byte
    lda VOCLINK             ; Link to old word
    sta (DP),y
    iny
    lda VOCLINK+1
    sta (DP),y
    cpy_wptr DP,VOCLINK     ; VOCLINK <- DP as start of the new word
    iny                     ; Advance DP to just after word|link
    tya
    clc
    adc DP
    sta DP
    lda #$00
    adc DP+1
    sta DP+1
    ldy #$00                ; CFA <- `CONSTANT CFA`
    lda #OPC_JMP_abs        ; JMP constant
    sta (DP),Y
    iny
    store_iyy_w constant,DP ; .word constantLo constantHi   [Y+=2]
    store_iy_ptr DP,DP      ; .word CFA                     [Y+=1]
    adc_w #$05,DP           ; DP += `JMP constantLo constantHi cfaLo cfaHi`
    jmp exit

FORTH_WORD "interpret"      ; ------------------------------------------L2269-
interpret:                  ; INTERPRET ( -- )
    jmp enter
interpret_loop:
    .word bl
    .word word
    .word p_find_p
    .word p_state_exec_p
    .word q_stack           ; Ensure stack is okay
    .word branch
    .word interpret_loop

FORTH_WORD "quit"           ; ------------------------------------------L2381-
quit:                       ; QUIT ( -- )
                            ; TODO: 0 BLK !
    jmp enter
    .word p_reset_p
    .word query
    .word interpret
    .word p_ok_p
    .word quit              ; Loop back to QUIT as we just (RESET) the RSTACK!

FORTH_WORD "(reset)"        ; ------------------------------------------------
p_reset_p:                  ; (RESET) ( -- )
    stx XSAVE
    ldx RRESET              ; S: Reset RSTACK, but save what came before coin
    txs
    ldx XSAVE
    jmp next

.byte "pad"

FORTH_WORD "."              ; ------------------------------------------L3562-
dot:                        ; . (n -- )
    jsr dot_sub
    jmp next
dot_sub:                    ; Subroutine called from . and .S
    lda PSTACK,X            ; Load lo-byte from top pstack cell
    tay
    inx
    lda PSTACK,X            ; Load hi-byte from top pstack cell
    inx
    stx XSAVE               ; Save pstack pointer now that value is popped
    tax                     ; X = hi-byte of cell
    tya                     ; A = lo-byte of cell
    jsr PRNTHEX4            ; TODO: print value according to BASE
    ldx XSAVE               ; Restore pstack pointer
    rts

w9990:
FORTH_WORD "noop"           ; ------------------------------------------------
noop:                       ; Debug word that does nothing
    jmp enter
    .word exit

w9999:
FORTH_WORD "break"          ; ------------------------------------------------
break:                      ; Debug word to go to C128 monitor
    brk

voc_end:
FORTH_WORD ""               ; Next word to be defined (by user)

