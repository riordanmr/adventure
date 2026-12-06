SKIPF,SETFILE.
UNLOAD,B1,L1,ADVNDA,ADVENT,TTYDMP,OLDB1.
REWIND,NEWB1.
NEWNAME,NEWB1,OLDB1.
COMMENT. ATTACH,ADVNDA,MRRADVNDA.
DAYMSG,PART.
FTN4,I=SETFILE,B=B1,L=L1,OPT=2,UO.
REWIND,OLDB1,B1.
COMMENT. HAL,L*UIC,COPYL,OLDB1,B1,NEWB1,ADD.
COPY,B1,NEWB1.
COMMENT. DEBUG.
HAL,L*MRR.
LDSET,PRESET=ZERO.
LOAD,NEWB1.
NOGO,ADVENT.
ADVENT.
*EOR
C$    DEBUG
C$    ARRAYS
      PROGRAM ADVENT(INPUT=66,OUTPUT=66,ADVNDA=/250,TAPE1=ADVNDA,
     + DEBUG=OUTPUT)
C  ADVENTURES                                                            ADVENT      3
C  CURRENT LIMITS:                                                       ADVENT      4
C      9800 WORDS OF MESSAGE TEXT (LINES, LINSIZ).
C       750 TRAVEL OPTIONS (TRAVEL, TRVSIZ).                             ADVENT      6
C       300 VOCABULARY WORDS (KTAB, ATAB, TABSIZ).                       ADVENT      7
C       150 LOCATIONS (LTEXT, STEXT, KEY, COND, ABB, ATLOC, LOCSIZ).     ADVENT      8
C       100 OBJECTS (PLAC, PLACE, FIXD, FIXED, LINK (TWICE), PTEXT, PROP ADVENT      9
C        35 "ACTION" VERBS (ACTSPK, VRBSIZ).                             ADVENT     10
C       205 RANDOM MESSAGES (RTEXT, RTXSIZ).                             ADVENT     11
C        12 DIFFERENT PLAYER CLASSIFICATIONS (CTEXT, CVAL, CLSMAX).      ADVENT     12
C        20 HINTS, LESS 3 (HINTLC, HINTED, HINTS, HNTSIZ).               ADVENT     13
C        35 MAGIC MESSAGES (MTEXT, MAGSIZ).                              ADVENT     14
C  THERE ARE ALSO LIMITS WHICH CANNOT BE EXCEEDED DUE TO THE STRUCTURE O ADVENT     15
C  THE DATABASE.  (E.G., THE VOCABULARY USES N/1000 TO DETERMINE WORD TY ADVENT     16
C  SO THERE CAN*T BE MORE THAN 1000 WORDS.)  THESE UPPER LIMITS ARE:     ADVENT     17
C       1000 NON-SYNONYMOUS VOCABULARY WORDS                             ADVENT     18
C       300 LOCATIONS                                                    ADVENT     19
C       100 OBJECTS                                                      ADVENT     20
C                                                                        ADVENT     21
      IMPLICIT INTEGER(A-Z)                                              ADVENT     22
      LOGICAL DSEEN,BLKLIN,HINTED,YES,START                              ADVENT     23
      LOGICAL TOTING,HERE,AT,BITSET,DARK,WZDARK,LMWARN,CLOSNG,PANIC      ADVENT     24
      LOGICAL        CLOSED,GAVEUP,SCORNG,DEMO,YEA                       ADVENT     25
      LOGICAL PCT,WIZARD,FORCED                                          ADVENT     26
      COMMON /EXECMSG/ MRR0
      COMMON /TXTCOM/ RTEXT,LINES                                        ADVENT     27
      COMMON /BLKCOM/ BLKLIN                                             ADVENT     28
      COMMON /VOCCOM/ KTAB,ATAB,TABSIZ                                   ADVENT     29
      COMMON /PLACOM/ ATLOC,LINK,PLACE,FIXED,HOLDNG                      ADVENT     30
      COMMON /MTXCOM/ MTEXT                                              ADVENT     31
      COMMON /PTXCOM/ PTEXT                                              ADVENT     32
      COMMON /ABBCOM/ ABB                                                ADVENT     33
      COMMON /WIZCOM/ WKDAY,WKEND,HOLID,HBEGIN,HEND,HNAME                ADVENT     34
      COMMON /WIZ2/ SHORT,MAGIC,MAGNM,LATNCY,SAVED,SAVET,SETUP           ADVENT     35
                                                                         ADVENT     36
      DIMENSION LINES(9800)
      DIMENSION TRAVEL(750)                                              ADVENT     38
      DIMENSION KTAB(300),ATAB(300)                                      ADVENT     39
      DIMENSION LTEXT(150),STEXT(150),KEY(150),COND(150),ABB(150)        ADVENT     40
      DIMENSION ATLOC(150)                                               ADVENT     41
      DIMENSION PLAC(100),PLACE(100),FIXD(100),FIXED(100),LINK(200),
     1PTEXT(100),PROP(100)                                               ADVENT     43
      DIMENSION ACTSPK(35)                                               ADVENT     44
      DIMENSION RTEXT(205)                                               ADVENT     45
      DIMENSION CTEXT(12),CVAL(12)                                       ADVENT     46
      DIMENSION HINTLC(20),HINTED(20),HINTS(20,4)                        ADVENT     47
      DIMENSION MTEXT(35)                                                ADVENT     48
      DIMENSION TK(20),DSEEN(6),DLOC(6),ODLOC(6),HNAME(4)                ADVENT     49
                                                                         ADVENT     50
      DATA LINSIZ/9800/,TRVSIZ/750/,TABSIZ/300/,LOCSIZ/150/
      DATA VRBSIZ/35/,RTXSIZ/205/,CLSMAX/12/,HNTSIZ/20/,MAGSIZ/35/       ADVENT     52
      DATA SETUP/0/,BLKLIN/.TRUE./                                       ADVENT     53
C   STATEMENT FUNCTIONS                                                  ADVENT     54
C                                                                        ADVENT     55
C                                                                        ADVENT     56
C  TOTING(OBJ)  = TRUE IF THE OBJ IS BEING CARRIED                       ADVENT     57
C  HERE(OBJ)    = TRUE IF THE OBJ IS AT "LOC" (OR IS BEING CARRIED)      ADVENT     58
C  AT(OBJ)      = TRUE IF ON EITHER SIDE OF TWO-PLACED OBJECT            ADVENT     59
C  LIQ(DUMMY)   = OBJECT NUMBER OF LIQUID IN BOTTLE                      ADVENT     60
C  LIQLOC(LOC)  = OBJECT NUMBER OF LIQUID (IF ANY) AT LOC                ADVENT     61
C  BITSET(L,N)  = TRUE IF COND(L) HAS BIT N SET (BIT 0 IS UNITS BIT)     ADVENT     62
C  FORCED(LOC)  = TRUE IF LOC MOVES WITHOUT ASKING FOR INPUT (COND=2)    ADVENT     63
C  DARK(DUMMY)  = TRUE IF LOCATION "LOC" IS DARK                         ADVENT     64
C  PCT(N)       = TRUE N  OF THE TIME (N INTEGER FROM 0 TO 100)          ADVENT     65
C                                                                        ADVENT     66
C  WZDARK SAYS WHETHER THE LOC HE*S LEAVING WAS DARK                     ADVENT     67
C  LMWARN SAYS WHETHER HE*S BEEN WARNED ABOUT LAMP GOING DIM             ADVENT     68
C  CLOSNG SAYS WHETHER ITS CLOSING TIME YET                              ADVENT     69
C  PANIC SAYS WHETHER HE*S FOUND OUT HE*S TRAPPED IN THE CAVE            ADVENT     70
C  CLOSED SAYS WHETHER WE*RE ALL THE WAY CLOSED                          ADVENT     71
C  GAVEUP SAYS WHETHER HE EXITED VIA "QUIT"                              ADVENT     72
C  SCORNG INDICATES TO THE SCORE ROUTINE WHETHER WE*RE DOING A "SCORE" C ADVENT     73
C  DEMO IS TRUE IF THIS IS A PRIME-TIME DEMONSTRATION GAME               ADVENT     74
C  YEA IS RANDOM YES/NO REPLY                                            ADVENT     75
                                                                         ADVENT     76
      TOTING(OBJ)=PLACE(OBJ).EQ.-1                                       ADVENT     77
      HERE(OBJ)=PLACE(OBJ).EQ.LOC.OR.TOTING(OBJ)                         ADVENT     78
      AT(OBJ)=PLACE(OBJ).EQ.LOC.OR.FIXED(OBJ).EQ.LOC                     ADVENT     79
      LIQ2(PBOTL)=(1-PBOTL)*WATER+(PBOTL/2)*(WATER+OIL)                  ADVENT     80
      LIQ(DUMMY)=LIQ2(MAX0(PROP(BOTTLE),-1-PROP(BOTTLE)))                ADVENT     81
      LIQLOC(LOC)=LIQ2((MOD(COND(LOC)/2*2,8)-5)*MOD(COND(LOC)/4,2)+1)    ADVENT     82
      BITSET(L,N)=(COND(L).AND.SHIFT(1,N)).NE.0                          ADVENT     83
      FORCED(LOC)=COND(LOC).EQ.2                                         ADVENT     84
      PCT(N)=RAN(100).LT.N                                               ADVENT     85
      DARK(DUMMY)=MOD(COND(LOC),2).EQ.0.AND.(PROP(LAMP).EQ.0.OR.         ADVENT     86
     1.NOT.HERE(LAMP))                                                   ADVENT     87
C                                                                        ADVENT     88
C                                                                        ADVENT     89
C  THE DATA FILE CONTAINS SEVERAL SECTIONS.  EACH BEGINS WITH A LINE CON ADVENT     90
C  A NUMBER IDENTIFYING THE SECTION, AND ENDS WITH A LINE CONTAINING "-1 ADVENT     91
C                                                                        ADVENT     92
C  SECTION 1: LONG FORM DESCRIPTIONS.  EACH LINE CONTAINS A LOCATION NUM ADVENT     93
C       A TAB, AND A LINE OF TEXT.  THE SET OF (NECESSARILY ADJACENT) LI ADVENT     94
C       WHOSE NUMBERS ARE X FORM THE LONG DESCRIPTION OF LOCATION X.     ADVENT     95
C  SECTION 2: SHORT FORM DESCRIPTIONS.  SAME FORMAT AS LONG FORM.  NOT A ADVENT     96
C       PLACES HAVE SHORT DESCRIPTIONS.                                  ADVENT     97
C  SECTION 3: TRAVEL TABLE.  EACH LINE CONTAINS A LOCATION NUMBER (X), A ADVENT     98
C       LOCATION NUMBER (Y), AND A LIST OF MOTION NUMBERS (SEE SECTION 4 ADVENT     99
C       EACH MOTION REPRESENTS A VERB WHICH WILL  GO TO  Y IF CURRENTLY  ADVENT    100
C       Y, IN TURN, IS INTERPRETED AS FOLLOWS.  LET M=Y/1000, N=Y MOD 10 ADVENT    101
C               IF N<=300       IT IS THE LOCATION TO  GO TO .           ADVENT    102
C               IF 300<N<=500   N-300 IS USED IN A COMPUTED GO TO TO     ADVENT    103
C                                       A SECTION OF SPECIAL CODE.       ADVENT    104
C               IF N>500        MESSAGE N-500 FROM SECTION 6 IS PRINTED, ADVENT    105
C                                       AND HE STAYS WHEREVER HE IS.     ADVENT    106
C       MEANWHILE, M SPECIFIES THE CONDITIONS ON THE MOTION.             ADVENT    107
C               IF M=0          IT*S UNCONDITIONAL.                      ADVENT    108
C               IF 0<M<100      IT IS DONE WITH M  PROBABILITY.          ADVENT    109
C               IF M=100        UNCONDITIONAL, BUT FORBIDDEN TO DWARVES. ADVENT    110
C               IF 100<M<=200   HE MUST BE CARRYING OBJECT M-100.        ADVENT    111
C               IF 200<M<=300   MUST BE CARRYING OR IN SAME ROOM AS M-20 ADVENT    112
C               IF 300<M<=400   PROP(M MOD 100) MUST *NOT* BE 0.         ADVENT    113
C               IF 400<M<=500   PROP(M MOD 100) MUST *NOT* BE 1.         ADVENT    114
C               IF 500<M<=600   PROP(M MOD 100) MUST *NOT* BE 2, ETC.    ADVENT    115
C       IF THE CONDITION (IF ANY) IS NOT MET, THEN THE NEXT *DIFFERENT*  ADVENT    116
C       "DESTINATION" VALUE IS USED (UNLESS IT FAILS TO MEET *ITS* CONDI ADVENT    117
C       IN WHICH CASE THE NEXT IS FOUND, ETC.).  TYPICALLY, THE NEXT DES ADVENT    118
C       BE FOR ONE OF THE SAME VERBS, SO THAT ITS ONLY USE IS AS THE ALT ADVENT    119
C       DESTINATION FOR THOSE VERBS.  FOR INSTANCE:                      ADVENT    120
C               15      110022  29      31      34      35      23       ADVENT    121
C               15      14      29                                       ADVENT    122
C       THIS SAYS THAT, FROM LOC 15, ANY OF THE VERBS 29, 31, ETC., WILL ADVENT    123
C       HIM TO 22 IF HE*S CARRYING OBJECT 10, AND OTHERWISE WILL  GO TO  ADVENT    124
C               11      303008  49                                       ADVENT    125
C               11      9       50                                       ADVENT    126
C       THIS SAYS THAT, FROM 11, 49 TAKES HIM TO 8 UNLESS PROP(3)=0, IN  ADVENT    127
C       CASE HE GOES TO 9.  VERB 50 TAKES HIM TO 9 REGARDLESS OF PROP(3) ADVENT    128
C  SECTION 4: VOCABULARY.  EACH LINE CONTAINS A NUMBER (N), A TAB, AND A ADVENT    129
C       FIVE-LETTER WORD.  CALL M=N/1000.  IF M=0, THEN THE WORD IS A MO ADVENT    130
C       VERB FOR USE IN TRAVELLING (SEE SECTION 3).  ELSE, IF M=1, THE W ADVENT    131
C       AN OBJECT.  ELSE, IF M=2, THE WORD IS AN ACTION VERB (SUCH AS "C ADVENT    132
C       OR "ATTACK").  ELSE, IF M=3, THE WORD IS A SPECIAL CASE VERB (SU ADVENT    133
C       "DIG") AND N MOD 1000 IS AN INDEX INTO SECTION 6.  OBJECTS FROM  ADVENT    134
C       (CURRENTLY, ANYWAY) 79 ARE CONSIDERED TREASURES (FOR PIRATE, CLO ADVENT    135
C  SECTION 5: OBJECT DESCRIPTIONS.  EACH LINE CONTAINS A NUMBER (N), A T ADVENT    136
C       AND A MESSAGE.  IF N IS FROM 1 TO 100, THE MESSAGE IS THE "INVEN ADVENT    137
C       MESSAGE FOR OBJECT N.  OTHERWISE, N SHOULD BE 000, 100, 200, ETC ADVENT    138
C       THE MESSAGE SHOULD BE THE DESCRIPTION OF THE PRECEDING OBJECT WH ADVENT    139
C       PROP VALUE IS N/100.  THE N/100 IS USED ONLY TO DISTINGUISH MULT ADVENT    140
C       MESSAGES FROM MULTI-LINE MESSAGES; THE PROP INFO ACTUALLY REQUIR ADVENT    141
C       MESSAGES FOR AN OBJECT TO BE PRESENT AND CONSECUTIVE.  PROPERTIE ADVENT    142
C       PRODUCE NO MESSAGE SHOULD BE GIVEN THE MESSAGE ">$<".            ADVENT    143
C  SECTION 6: ARBITRARY MESSAGES.  SAME FORMAT AS SECTIONS 1, 2, AND 5,  ADVENT    144
C       THE NUMBERS BEAR NO RELATION TO ANYTHING (EXCEPT FOR SPECIAL VER ADVENT    145
C       IN SECTION 4).                                                   ADVENT    146
C  SECTION 7: OBJECT LOCATIONS.  EACH LINE CONTAINS AN OBJECT NUMBER AND ADVENT    147
C       INITIAL LOCATION (ZERO (OR OMITTED) IF NONE).  IF THE OBJECT IS  ADVENT    148
C       IMMOVABLE, THE LOCATION IS FOLLOWED BY A "-1".  IF IT HAS TWO LO ADVENT    149
C       (E.G. THE GRATE) THE FIRST LOCATION IS FOLLOWED WITH THE SECOND, ADVENT    150
C       THE OBJECT IS ASSUMED TO BE IMMOVABLE.                           ADVENT    151
C  SECTION 8: ACTION DEFAULTS.  EACH LINE CONTAINS AN "ACTION-VERB" NUMB ADVENT    152
C       THE INDEX (IN SECTION 6) OF THE DEFAULT MESSAGE FOR THE VERB.    ADVENT    153
C  SECTION 9: LIQUID ASSETS, ETC.  EACH LINE CONTAINS A NUMBER (N) AND U ADVENT    154
C       LOCATION NUMBERS.  BIT N (WHERE 0 IS THE UNITS BIT) IS SET IN CO ADVENT    155
C       FOR EACH LOC GIVEN.  THE COND BITS CURRENTLY ASSIGNED ARE:       ADVENT    156
C               0       LIGHT                                            ADVENT    157
C               1       IF BIT 2 IS ON: ON FOR OIL, OFF FOR WATER        ADVENT    158
C               2       LIQUID ASSET, SEE BIT 1                          ADVENT    159
C               3       PIRATE DOESN*T GO HERE UNLESS FOLLOWING PLAYER   ADVENT    160
C       OTHER BITS ARE USED TO INDICATE AREAS OF INTEREST TO "HINT" ROUT ADVENT    161
C               4       TRYING TO GET INTO CAVE                          ADVENT    162
C               5       TRYING TO CATCH BIRD                             ADVENT    163
C               6       TRYING TO DEAL WITH SNAKE                        ADVENT    164
C               7       LOST IN MAZE                                     ADVENT    165
C               8       PONDERING DARK ROOM                              ADVENT    166
C               9       AT WITT*S END                                    ADVENT    167
C       COND(LOC) IS SET TO 2, OVERRIDING ALL OTHER BITS, IF LOC HAS FOR ADVENT    168
C       MOTION.                                                          ADVENT    169
C  SECTION 10: CLASS MESSAGES.  EACH LINE CONTAINS A NUMBER (N), A TAB,  ADVENT    170
C       MESSAGE DESCRIBING A CLASSIFICATION OF PLAYER.  THE SCORING SECT ADVENT    171
C       SELECTS THE APPROPRIATE MESSAGE, WHERE EACH MESSAGE IS CONSIDERE ADVENT    172
C       APPLY TO PLAYERS WHOSE SCORES ARE HIGHER THAN THE PREVIOUS N BUT ADVENT    173
C       HIGHER THAN THIS N.  NOTE THAT THESE SCORES PROBABLY CHANGE WITH ADVENT    174
C       MODIFICATION (AND PARTICULARLY EXPANSION) OF THE PROGRAM.        ADVENT    175
C  SECTION 11: HINTS.  EACH LINE CONTAINS A HINT NUMBER (CORRESPONDING T ADVENT    176
C       COND BIT, SEE SECTION 9), THE NUMBER OF TURNS HE MUST BE AT THE  ADVENT    177
C       LOC(S) BEFORE TRIGGERING THE HINT, THE POINTS DEDUCTED FOR TAKIN ADVENT    178
C       HINT, THE MESSAGE NUMBER (SECTION 6) OF THE QUESTION, AND THE ME ADVENT    179
C       NUMBER OF THE HINT.  THESE VALUES ARE STASHED IN THE "HINTS" ARR ADVENT    180
C       HNTMAX IS SET TO THE MAX HINT NUMBER (<= HNTSIZ).  NUMBERS 1-3 A ADVENT    181
C       UNUSABLE SINCE COND BITS ARE OTHERWISE ASSIGNED, SO 2 IS USED TO ADVENT    182
C       REMEMBER IF HE*S READ THE CLUE IN THE REPOSITORY, AND 3 IS USED  ADVENT    183
C       REMEMBER WHETHER HE ASKED FOR INSTRUCTIONS (GETS MORE TURNS, BUT ADVENT    184
C       POINTS).                                                         ADVENT    185
C  SECTION 12: MAGIC MESSAGES. IDENTICAL TO SECTION 6 EXCEPT PUT IN A SE ADVENT    186
C       SECTION FOR EASIER REFERENCE.  MAGIC MESSAGES ARE USED BY THE ST ADVENT    187
C       MAINTENANCE MODE, AND RELATED ROUTINES.                          ADVENT    188
C  SECTION 0: END OF DATABASE.                                           ADVENT    189
C   READ THE DATABASE IF WE HAVE NOT YET DONE SO                         ADVENT    190
                                                                         ADVENT    191
      CALL NOBLANK
      IF(SETUP.NE.0) GO TO  1100                                         ADVENT    192
      PRINT 1000                                                         ADVENT    193
1000  FORMAT(1H ,17HINITIALIZING              )
                                                                         ADVENT    195
C  CLEAR OUT THE VARIOUS TEXT-POINTER ARRAYS.  ALL TEXT IS STORED IN ARR ADVENT    196
C  LINES; EACH LINE IS PRECEDED BY A WORD POINTING TO THE NEXT POINTER ( ADVENT    197
C  THE WORD FOLLOWING THE END OF THE LINE).  THE POINTER IS NEGATIVE IF  ADVENT    198
C  FIRST LINE OF A MESSAGE.  THE TEXT-POINTER ARRAYS CONTAIN INDICES OF  ADVENT    199
C  POINTER-WORDS IN LINES.  STEXT(N) IS SHORT DESCRIPTION OF LOCATION N. ADVENT    200
C  LTEXT(N) IS LONG DESCRIPTION.  PTEXT(N) POINTS TO MESSAGE FOR PROP(N) ADVENT    201
C  SUCCESSIVE PROP MESSAGES ARE FOUND BY CHASING POINTERS.  RTEXT CONTAI ADVENT    202
C  SECTION 6*S STUFF.  CTEXT(N) POINTS TO A PLAYER-CLASS MESSAGE.  MTEXT ADVENT    203
C  SECTION 12.  WE ALSO CLEAR COND.  SEE DESCRIPTION OF SECTION 9 FOR DE ADVENT    204
                                                                         ADVENT    205
      DO 1001 I=1,300                                                    ADVENT    206
      IF(I.LE.100)   PTEXT(I)=0                                          ADVENT    207
      IF(I.LE.RTXSIZ)RTEXT(I)=0                                          ADVENT    208
      IF(I.LE.CLSMAX)CTEXT(I)=0                                          ADVENT    209
      IF(I.LE.MAGSIZ)MTEXT(I)=0                                          ADVENT    210
      IF(I.GT.LOCSIZ) GO TO  1001                                        ADVENT    211
      STEXT(I)=0                                                         ADVENT    212
      LTEXT(I)=0                                                         ADVENT    213
      COND(I)=0                                                          ADVENT    214
1001  CONTINUE                                                           ADVENT    215
                                                                         ADVENT    216
      REWIND 1
      SETUP=1                                                            ADVENT    218
      LINUSE=1                                                           ADVENT    219
      TRVS=2
      CLSSES=1                                                           ADVENT    221
                                                                         ADVENT    222
C  START NEW DATA SECTION.  SECT IS THE SECTION NUMBER.                  ADVENT    223
                                                                         ADVENT    224
1002  READ(1,1003)SECT                                                   ADVENT    225
1003  FORMAT(I4)
      OLDLOC=-1                                                          ADVENT    227
      GO TO (1100,1004,1004,1030,1040,1004,1004,1050,1060,1070,1004,     ADVENT    228
     11080,1004) (SECT+1)                                                ADVENT    229
C             (0)  (1)  (2)  (3)  (4)  (5)  (6)  (7)  (8)  (9)  (10)     ADVENT    230
C            (11) (12)                                                   ADVENT    231
      CALL BUG(9)                                                        ADVENT    232
                                                                         ADVENT    233
C  SECTIONS 1, 2, 5, 6, 10, 12.  READ MESSAGES AND SET UP POINTERS.      ADVENT    234
                                                                         ADVENT    235
1004  CONTINUE
      G=LINUSE+1                                                         ADVENT    236
      G1=LINUSE+14                                                       ADVENT    237
      READ(1,1005)LOC,(LINES(J),J=G,G1),KK
1005  FORMAT(I4,1X,15A5)
      IF(KK.NE.1H )CALL BUG(0)                                           ADVENT    240
      IF(LOC.EQ.-1) GO TO  1002                                          ADVENT    241
      DO 1006 K=1,14                                                     ADVENT    242
      KK=LINUSE+15-K                                                     ADVENT    243
      IF(LINES(KK).NE.1H ) GO TO  1007                                   ADVENT    244
1006  CONTINUE                                                           ADVENT    245
      IF(LOC.EQ.0) GO TO  1004                                           ADVENT    246
C  ABOVE KLUGE IS TO AVOID F40 BUG IF CRLF BROKEN ACROSS RECORD BOUNDARY ADVENT    247
      CALL BUG(1)                                                        ADVENT    248
1007  LINES(LINUSE)=KK+1                                                 ADVENT    249
      IF(LOC.EQ.OLDLOC) GO TO  1020                                      ADVENT    250
      LINES(LINUSE)=-LINES(LINUSE)                                       ADVENT    251
      IF(SECT.EQ.12) GO TO  1013                                         ADVENT    252
      IF(SECT.EQ.10) GO TO  1012                                         ADVENT    253
      IF(SECT.EQ.6) GO TO  1011                                          ADVENT    254
      IF(SECT.EQ.5) GO TO  1010                                          ADVENT    255
      IF(SECT.EQ.1) GO TO  1008                                          ADVENT    256
                                                                         ADVENT    257
      STEXT(LOC)=LINUSE                                                  ADVENT    258
      GO TO  1020                                                        ADVENT    259
                                                                         ADVENT    260
1008  LTEXT(LOC)=LINUSE                                                  ADVENT    261
      GO TO  1020                                                        ADVENT    262
                                                                         ADVENT    263
1010  IF(LOC.GT.0.AND.LOC.LE.100)  PTEXT(LOC)=LINUSE                     ADVENT    264
      GO TO  1020                                                        ADVENT    265
                                                                         ADVENT    266
1011  IF(LOC.GT.RTXSIZ)CALL BUG(6)                                       ADVENT    267
      RTEXT(LOC)=LINUSE                                                  ADVENT    268
      GO TO  1020                                                        ADVENT    269
                                                                         ADVENT    270
1012  CTEXT(CLSSES)=LINUSE                                               ADVENT    271
      CVAL(CLSSES)=LOC                                                   ADVENT    272
      CLSSES=CLSSES+1                                                    ADVENT    273
      GO TO  1020                                                        ADVENT    274
                                                                         ADVENT    275
1013  IF(LOC.GT.MAGSIZ)CALL BUG(6)                                       ADVENT    276
      MTEXT(LOC)=LINUSE                                                  ADVENT    277
                                                                         ADVENT    278
1020  LINUSE=KK+1                                                        ADVENT    279
      LINES(LINUSE)=-1                                                   ADVENT    280
      OLDLOC=LOC                                                         ADVENT    281
      IF(LINUSE+14.GT.LINSIZ)CALL BUG(2)                                 ADVENT    282
      GO TO  1004                                                        ADVENT    283
                                                                         ADVENT    284
C  THE STUFF FOR SECTION 3 IS ENCODED HERE.  EACH "FROM-LOCATION" GETS A ADVENT    285
C  CONTIGUOUS SECTION OF THE "TRAVEL" ARRAY.  EACH ENTRY IN TRAVEL IS    ADVENT    286
C  NEWLOC*1000 + KEYWORD (FROM SECTION 4, MOTION VERBS), AND IS NEGATED  ADVENT    287
C  THIS IS THE LAST ENTRY FOR THIS LOCATION.  KEY(N) IS THE INDEX IN TRA ADVENT    288
C  OF THE FIRST OPTION AT LOCATION N.                                    ADVENT    289
                                                                         ADVENT    290
1030  READ(1,1031)LOC,NEWLOC,TK                                          ADVENT    291
1031  FORMAT(I4,21I8)
      IF(LOC.EQ.0) GO TO  1030                                           ADVENT    293
C  ABOVE KLUGE IS TO AVOID AFOREMENTIONED F40 BUG                        ADVENT    294
      IF(LOC.EQ.-1) GO TO  1002                                          ADVENT    295
      IF(KEY(LOC).NE.0) GO TO  1033                                      ADVENT    296
      KEY(LOC)=TRVS                                                      ADVENT    297
      GO TO  1035                                                        ADVENT    298
1033  TRAVEL(TRVS-1)=-TRAVEL(TRVS-1)                                     ADVENT    299
1035  DO 1037 L=1,20                                                     ADVENT    300
      IF(TK(L).EQ.0) GO TO  1039                                         ADVENT    301
      TRAVEL(TRVS)=NEWLOC*1000+TK(L)                                     ADVENT    302
      TRVS=TRVS+1                                                        ADVENT    303
      IF(TRVS.EQ.TRVSIZ)CALL BUG(3)                                      ADVENT    304
1037  CONTINUE                                                           ADVENT    305
1039  TRAVEL(TRVS-1)=-TRAVEL(TRVS-1)                                     ADVENT    306
      GO TO  1030                                                        ADVENT    307
                                                                         ADVENT    308
C  HERE WE READ IN THE VOCABULARY.  KTAB(N) IS THE WORD NUMBER, ATAB(N)  ADVENT    309
C  THE CORRESPONDING WORD.  THE -1 AT THE END OF SECTION 4 IS LEFT IN KT ADVENT    310
C  AS AN END-MARKER.  THE WORDS ARE GIVEN A MINIMAL HASH TO MAKE READING ADVENT    311
C  CORE-IMAGE HARDER.  NOTE THAT */7-08* HAD BETTER NOT BE IN THE LIST,  ADVENT    312
C  IT COULD HASH TO -1.                                                  ADVENT    313
                                                                         ADVENT    314
1040  DO 1042 TABNDX=1,TABSIZ                                            ADVENT    315
1043  READ(1,1041)KTAB(TABNDX),ATAB(TABNDX)                              ADVENT    316
1041  FORMAT(I4,1X,A5)
      IF(KTAB(TABNDX).EQ.0) GO TO  1043                                  ADVENT    318
C  ABOVE KLUGE IS TO AVOID AFOREMENTIONED F40 BUG                        ADVENT    319
      IF(KTAB(TABNDX).EQ.-1) GO TO  1002                                 ADVENT    320
1042  ATAB(TABNDX)=XOR(ATAB(TABNDX),5HPHROG)                             ADVENT    321
      CALL BUG(4)                                                        ADVENT    322
                                                                         ADVENT    323
C  READ IN THE INITIAL LOCATIONS FOR EACH OBJECT.  ALSO THE IMMOVABILITY ADVENT    324
C  PLAC CONTAINS INITIAL LOCATIONS OF OBJECTS.  FIXD IS -1 FOR IMMOVABLE ADVENT    325
C  OBJECTS (INCLUDING THE SNAKE), OR = SECOND LOC FOR TWO-PLACED OBJECTS ADVENT    326
                                                                         ADVENT    327
1050  READ(1,1031)OBJ,J,K                                                ADVENT    328
      IF(OBJ.EQ.-1) GO TO  1002                                          ADVENT    329
      PLAC(OBJ)=J                                                        ADVENT    330
      FIXD(OBJ)=K                                                        ADVENT    331
      GO TO  1050                                                        ADVENT    332
                                                                         ADVENT    333
C  READ DEFAULT MESSAGE NUMBERS FOR ACTION VERBS, STORE IN ACTSPK.       ADVENT    334
                                                                         ADVENT    335
1060  READ(1,1031)VERB,J                                                 ADVENT    336
      IF(VERB.EQ.-1) GO TO  1002                                         ADVENT    337
      ACTSPK(VERB)=J                                                     ADVENT    338
      GO TO  1060                                                        ADVENT    339
                                                                         ADVENT    340
C  READ INFO ABOUT AVAILABLE LIQUIDS AND OTHER CONDITIONS, STORE IN COND ADVENT    341
                                                                         ADVENT    342
1070  READ(1,1031)K,TK                                                   ADVENT    343
      IF(K.EQ.-1) GO TO  1002                                            ADVENT    344
      DO 1071 I=1,20                                                     ADVENT    345
      LOC=TK(I)                                                          ADVENT    346
      IF(LOC.EQ.0) GO TO  1070                                           ADVENT    347
      IF(BITSET(LOC,K))CALL BUG(8)                                       ADVENT    348
1071  COND(LOC)=COND(LOC)+SHIFT(1,K)                                     ADVENT    349
      GO TO  1070                                                        ADVENT    350
                                                                         ADVENT    351
C  READ DATA FOR HINTS.                                                  ADVENT    352
                                                                         ADVENT    353
1080  HNTMAX=0                                                           ADVENT    354
1081  READ(1,1031)K,TK                                                   ADVENT    355
      IF(K.EQ.-1) GO TO  1002                                            ADVENT    356
      IF(K.EQ.0) GO TO  1081                                             ADVENT    357
      IF(K.LT.0.OR.K.GT.HNTSIZ)CALL BUG(7)                               ADVENT    358
      DO 1083 I=1,4                                                      ADVENT    359
1083  HINTS(K,I)=TK(I)                                                   ADVENT    360
      HNTMAX=MAX0(HNTMAX,K)                                              ADVENT    361
      GO TO  1081                                                        ADVENT    362
C   FINISH CONSTRUCTING INTERNAL DATA FORMAT                             ADVENT    363
                                                                         ADVENT    364
C  IF SETUP=2 WE DON*T NEED TO DO THIS.  IT*S ONLY NECESSARY IF WE HAVEN ADVENT    365
C  IT AT ALL OR IF THE PROGRAM HAS BEEN RUN SINCE THEN.                  ADVENT    366
                                                                         ADVENT    367
1100  IF(SETUP.EQ.2)GO TO 1                                              ADVENT    368
      IF(SETUP.EQ.-1)GO TO 8305                                          ADVENT    369
                                                                         ADVENT    370
C  HAVING READ IN THE DATABASE, CERTAIN THINGS ARE NOW CONSTRUCTED.  PRO ADVENT    371
C  SET TO ZERO.  WE FINISH SETTING UP COND BY CHECKING FOR FORCED-MOTION ADVENT    372
C  ENTRIES.  THE PLAC AND FIXD ARRAYS ARE USED TO SET UP ATLOC(N) AS THE ADVENT    373
C  OBJECT AT LOCATION N, AND LINK(OBJ) AS THE NEXT OBJECT AT THE SAME LO ADVENT    374
C  AS OBJ.  (OBJ>100 INDICATES THAT FIXED(OBJ-100)=LOC; LINK(OBJ) IS STI ADVENT    375
C  CORRECT LINK TO USE.)  ABB IS ZEROED; IT CONTROLS WHETHER THE ABBREVI ADVENT    376
C  DESCRIPTION IS PRINTED.  COUNTS MOD 5 UNLESS "LOOK" IS USED.          ADVENT    377
                                                                         ADVENT    378
      DO 1101 I=1,100                                                    ADVENT    379
      PLACE(I)=0                                                         ADVENT    380
      PROP(I)=0                                                          ADVENT    381
      LINK(I)=0                                                          ADVENT    382
1101  LINK(I+100)=0                                                      ADVENT    383
                                                                         ADVENT    384
      DO 1102 I=1,LOCSIZ                                                 ADVENT    385
      ABB(I)=0                                                           ADVENT    386
      IF(LTEXT(I).EQ.0.OR.KEY(I).EQ.0)GO TO 1102                         ADVENT    387
      K=KEY(I)                                                           ADVENT    388
      IF(MOD(IABS(TRAVEL(K)),1000).EQ.1)COND(I)=2                        ADVENT    389
1102  ATLOC(I)=0                                                         ADVENT    390
                                                                         ADVENT    391
C  SET UP THE ATLOC AND LINK ARRAYS AS DESCRIBED ABOVE.  WE*LL USE THE D ADVENT    392
C  SUBROUTINE, WHICH PREFACES NEW OBJECTS ON THE LISTS.  SINCE WE WANT T ADVENT    393
C  IN THE OTHER ORDER, WE*LL RUN THE LOOP BACKWARDS.  IF THE OBJECT IS I ADVENT    394
C  LOCS, WE DROP IT TWICE.  THIS ALSO SETS UP "PLACE" AND "FIXED" AS COP ADVENT    395
C  "PLAC" AND "FIXD".  ALSO, SINCE TWO-PLACED OBJECTS ARE TYPICALLY BEST ADVENT    396
C  DESCRIBED LAST, WE*LL DROP THEM FIRST.                                ADVENT    397
                                                                         ADVENT    398
      DO 1106 I=1,100                                                    ADVENT    399
      K=101-I                                                            ADVENT    400
      IF(FIXD(K).LE.0)GO TO 1106                                         ADVENT    401
      CALL DROP(K+100,FIXD(K))                                           ADVENT    402
      CALL DROP(K,PLAC(K))                                               ADVENT    403
1106  CONTINUE                                                           ADVENT    404
                                                                         ADVENT    405
      DO 1107 I=1,100                                                    ADVENT    406
      K=101-I                                                            ADVENT    407
      FIXED(K)=FIXD(K)                                                   ADVENT    408
1107  IF(PLAC(K).NE.0.AND.FIXD(K).LE.0)CALL DROP(K,PLAC(K))              ADVENT    409
                                                                         ADVENT    410
C  TREASURES, AS NOTED EARLIER, ARE OBJECTS 50 THROUGH MAXTRS (CURRENTLY ADVENT    411
C  THEIR PROPS ARE INITIALLY -1, AND ARE SET TO 0 THE FIRST TIME THEY AR ADVENT    412
C  DESCRIBED.  TALLY KEEPS TRACK OF HOW MANY ARE NOT YET FOUND, SO WE KN ADVENT    413
C  WHEN TO CLOSE THE CAVE.  TALLY2 COUNTS HOW MANY CAN NEVER BE FOUND (E ADVENT    414
C  LOST BIRD OR BRIDGE).                                                 ADVENT    415
                                                                         ADVENT    416
      MAXTRS=79                                                          ADVENT    417
      TALLY=0                                                            ADVENT    418
      TALLY2=0                                                           ADVENT    419
      DO 1200 I=50,MAXTRS                                                ADVENT    420
      IF ( PTEXT(I) .NE. 0 ) PROP(I) = -1                                ADVENT    421
1200  TALLY=TALLY-PROP(I)                                                ADVENT    422
                                                                         ADVENT    423
C  CLEAR THE HINT STUFF.  HINTLC(I) IS HOW LONG HE*S BEEN AT LOC WITH CO ADVENT    424
C  I.  HINTED(I) IS TRUE IFF HINT I HAS BEEN USED.                       ADVENT    425
                                                                         ADVENT    426
      DO 1300 I=1,HNTMAX                                                 ADVENT    427
      HINTED(I)=.FALSE.                                                  ADVENT    428
1300  HINTLC(I)=0                                                        ADVENT    429
                                                                         ADVENT    430
C  DEFINE SOME HANDY MNEMONICS.  THESE CORRESPOND TO OBJECT NUMBERS.     ADVENT    431
                                                                         ADVENT    432
      KEYS=VOCAB(4HKEYS,1)                                               ADVENT    433
      LAMP=VOCAB(4HLAMP,1)                                               ADVENT    434
      GRATE=VOCAB(5HGRATE,1)                                             ADVENT    435
      CAGE=VOCAB(4HCAGE,1)                                               ADVENT    436
      ROD=VOCAB(3HROD,1)                                                 ADVENT    437
      ROD2=ROD+1                                                         ADVENT    438
      STEPS=VOCAB(5HSTEPS,1)                                             ADVENT    439
      BIRD=VOCAB(4HBIRD,1)                                               ADVENT    440
      DOOR=VOCAB(4HDOOR,1)                                               ADVENT    441
      PILLOW=VOCAB(5HPILLO,1)                                            ADVENT    442
      SNAKE=VOCAB(5HSNAKE,1)                                             ADVENT    443
      FISSUR=VOCAB(5HFISSU,1)                                            ADVENT    444
      TABLET=VOCAB(5HTABLE,1)                                            ADVENT    445
      CLAM=VOCAB(4HCLAM,1)                                               ADVENT    446
      OYSTER=VOCAB(5HOYSTE,1)                                            ADVENT    447
      MAGZIN=VOCAB(5HMAGAZ,1)                                            ADVENT    448
      DWARF=VOCAB(5HDWARF,1)                                             ADVENT    449
      KNIFE=VOCAB(5HKNIFE,1)                                             ADVENT    450
      FOOD=VOCAB(4HFOOD,1)                                               ADVENT    451
      BOTTLE=VOCAB(5HBOTTL,1)                                            ADVENT    452
      WATER=VOCAB(5HWATER,1)                                             ADVENT    453
      OIL=VOCAB(3HOIL,1)                                                 ADVENT    454
      PLANT=VOCAB(5HPLANT,1)                                             ADVENT    455
      PLANT2=PLANT+1                                                     ADVENT    456
      AXE=VOCAB(3HAXE,1)                                                 ADVENT    457
      MIRROR=VOCAB(5HMIRRO,1)                                            ADVENT    458
      DRAGON=VOCAB(5HDRAGO,1)                                            ADVENT    459
      CHASM=VOCAB(5HCHASM,1)                                             ADVENT    460
      TROLL=VOCAB(5HTROLL,1)                                             ADVENT    461
      TROLL2=TROLL+1                                                     ADVENT    462
      BEAR=VOCAB(4HBEAR,1)                                               ADVENT    463
      MESSAG=VOCAB(5HMESSA,1)                                            ADVENT    464
      VEND=VOCAB(5HVENDI,1)                                              ADVENT    465
      BATTER=VOCAB(5HBATTE,1)                                            ADVENT    466
                                                                         ADVENT    467
C  OBJECTS FROM 50 THROUGH WHATEVER ARE TREASURES.  HERE ARE A FEW.      ADVENT    468
                                                                         ADVENT    469
      NUGGET=VOCAB(4HGOLD,1)                                             ADVENT    470
      COINS=VOCAB(5HCOINS,1)                                             ADVENT    471
      CHEST=VOCAB(5HCHEST,1)                                             ADVENT    472
      EGGS=VOCAB(4HEGGS,1)                                               ADVENT    473
      TRIDNT=VOCAB(5HTRIDE,1)                                            ADVENT    474
      VASE=VOCAB(4HVASE,1)                                               ADVENT    475
      EMRALD=VOCAB(5HEMERA,1)                                            ADVENT    476
      PYRAM=VOCAB(5HPYRAM,1)                                             ADVENT    477
      PEARL=VOCAB(5HPEARL,1)                                             ADVENT    478
      RUG=VOCAB(3HRUG,1)                                                 ADVENT    479
      CHAIN=VOCAB(5HCHAIN,1)                                             ADVENT    480
                                                                         ADVENT    481
C  THESE ARE MOTION-VERB NUMBERS.                                        ADVENT    482
                                                                         ADVENT    483
      BACK=VOCAB(4HBACK,0)                                               ADVENT    484
      LOOK=VOCAB(4HLOOK,0)                                               ADVENT    485
      CAVE=VOCAB(4HCAVE,0)                                               ADVENT    486
      NULL=VOCAB(4HNULL,0)                                               ADVENT    487
      ENTRNC=VOCAB(5HENTRA,0)                                            ADVENT    488
      DPRSSN=VOCAB(5HDEPRE,0)                                            ADVENT    489
                                                                         ADVENT    490
C  AND SOME ACTION VERBS.                                                ADVENT    491
                                                                         ADVENT    492
      SAY=VOCAB(3HSAY,2)                                                 ADVENT    493
      LOCK=VOCAB(4HLOCK,2)                                               ADVENT    494
      THROW=VOCAB(5HTHROW,2)                                             ADVENT    495
      FIND=VOCAB(4HFIND,2)                                               ADVENT    496
      INVENT=VOCAB(5HINVEN,2)                                            ADVENT    497
                                                                         ADVENT    498
C  INITIALISE THE DWARVES.  DLOC IS LOC OF DWARVES, HARD-WIRED IN.  ODLO ADVENT    499
C  PRIOR LOC OF EACH DWARF, INITIALLY GARBAGE.  DALTLC IS ALTERNATE INIT ADVENT    500
C  FOR DWARF, IN CASE ONE OF THEM STARTS OUT ON TOP OF THE ADVENTURER.   ADVENT    501
C  OF THE 5 INITIAL LOCS ARE ADJACENT.)  DSEEN IS TRUE IF DWARF HAS SEEN ADVENT    502
C  DFLAG CONTROLS THE LEVEL OF ACTIVATION OF ALL THIS:                   ADVENT    503
C       0       NO DWARF STUFF YET (WAIT UNTIL REACHES HALL OF MISTS)    ADVENT    504
C       1       REACHED HALL OF MISTS, BUT HASN*T MET FIRST DWARF        ADVENT    505
C       2       MET FIRST DWARF, OTHERS START MOVING, NO KNIVES THROWN Y ADVENT    506
C       3       A KNIFE HAS BEEN THROWN (FIRST SET ALWAYS MISSES)        ADVENT    507
C       3+      DWARVES ARE MAD (INCREASES THEIR ACCURACY)               ADVENT    508
C  SIXTH DWARF IS SPECIAL (THE PIRATE).  HE ALWAYS STARTS AT HIS CHEST*S ADVENT    509
C  EVENTUAL LOCATION INSIDE THE MAZE.  THIS LOC IS SAVED IN CHLOC FOR RE ADVENT    510
C  THE DEAD END IN THE OTHER MAZE HAS ITS LOC STORED IN CHLOC2.          ADVENT    511
                                                                         ADVENT    512
      CHLOC=114                                                          ADVENT    513
      CHLOC2=140                                                         ADVENT    514
      DO 1700 I=1,6                                                      ADVENT    515
1700  DSEEN(I)=.FALSE.                                                   ADVENT    516
      DFLAG=0                                                            ADVENT    517
      DLOC(1)=19                                                         ADVENT    518
      DLOC(2)=27                                                         ADVENT    519
      DLOC(3)=33                                                         ADVENT    520
      DLOC(4)=44                                                         ADVENT    521
      DLOC(5)=64                                                         ADVENT    522
      DLOC(6)=CHLOC                                                      ADVENT    523
      DALTLC=18                                                          ADVENT    524
                                                                         ADVENT    525
C  OTHER RANDOM FLAGS AND COUNTERS, AS FOLLOWS:                          ADVENT    526
C       TURNS   TALLIES HOW MANY COMMANDS HE*S GIVEN (IGNORES YES/NO)    ADVENT    527
C       LIMIT   LIFETIME OF LAMP (NOT SET HERE)                          ADVENT    528
C       IWEST   HOW MANY TIMES HE*S SAID "WEST" INSTEAD OF "W"           ADVENT    529
C       KNFLOC  0 IF NO KNIFE HERE, LOC IF KNIFE HERE, -1 AFTER CAVEAT   ADVENT    530
C       DETAIL  HOW OFTEN WE*VE SAID "NOT ALLOWED TO GIVE MORE DETAIL"   ADVENT    531
C       ABBNUM  HOW OFTEN WE SHOULD PRINT NON-ABBREVIATED DESCRIPTIONS   ADVENT    532
C       MAXDIE  NUMBER OF REINCARNATION MESSAGES AVAILABLE (UP TO 5)     ADVENT    533
C       NUMDIE  NUMBER OF TIMES KILLED SO FAR                            ADVENT    534
C       HOLDNG  NUMBER OF OBJECTS BEING CARRIED                          ADVENT    535
C       DKILL   NUMBER OF DWARVES KILLED (UNUSED IN SCORING, NEEDED FOR  ADVENT    536
C       FOOBAR  CURRENT PROGRESS IN SAYING "FEE FIE FOE FOO".            ADVENT    537
C       BONUS   USED TO DETERMINE AMOUNT OF BONUS IF HE REACHES CLOSING  ADVENT    538
C       CLOCK1  NUMBER OF TURNS FROM FINDING LAST TREASURE TILL CLOSING  ADVENT    539
C       CLOCK2  NUMBER OF TURNS FROM FIRST WARNING TILL BLINDING FLASH   ADVENT    540
C       LOGICALS WERE EXPLAINED EARLIER                                  ADVENT    541
                                                                         ADVENT    542
      TURNS=0                                                            ADVENT    543
      LMWARN=.FALSE.                                                     ADVENT    544
      IWEST=0                                                            ADVENT    545
      KNFLOC=0                                                           ADVENT    546
      DETAIL=0                                                           ADVENT    547
      ABBNUM=5                                                           ADVENT    548
      DO 1800 IND=1,5                                                    ADVENT    549
      I=0                                                                ADVENT    550
      IF(RTEXT(2*I+81) .NE. 0 ) MAXDIE = I+1                             ADVENT    551
      I=I+1                                                              ADVENT    552
1800  CONTINUE                                                           ADVENT    553
      NUMDIE=0                                                           ADVENT    554
      HOLDNG=0                                                           ADVENT    555
      DKILL=0                                                            ADVENT    556
      FOOBAR=0                                                           ADVENT    557
      BONUS=0                                                            ADVENT    558
      CLOCK1=30                                                          ADVENT    559
      CLOCK2=50                                                          ADVENT    560
      SAVED=0                                                            ADVENT    561
      CLOSNG=.FALSE.                                                     ADVENT    562
      PANIC=.FALSE.                                                      ADVENT    563
      CLOSED=.FALSE.                                                     ADVENT    564
      GAVEUP=.FALSE.                                                     ADVENT    565
      SCORNG=.FALSE.                                                     ADVENT    566
                                                                         ADVENT    567
C  IF SETUP=1, REPORT ON AMOUNT OF ARRAYS ACTUALLY USED, TO PERMIT REDUC ADVENT    568
                                                                         ADVENT    569
      IF(SETUP.NE.1)GO TO 1                                              ADVENT    570
      SETUP=2                                                            ADVENT    571
                                                                         ADVENT    572
      DO 1998 K=1,LOCSIZ                                                 ADVENT    573
      KK=LOCSIZ+1-K                                                      ADVENT    574
      IF(LTEXT(KK).NE.0)GO TO 1997                                       ADVENT    575
1998  CONTINUE                                                           ADVENT    576
                                                                         ADVENT    577
      OBJ=0                                                              ADVENT    578
1997  DO 1996 K=1,100                                                    ADVENT    579
1996  IF(PTEXT(K).NE.0)OBJ=OBJ+1                                         ADVENT    580
                                                                         ADVENT    581
      DO 1995 K=1,TABNDX                                                 ADVENT    582
1995  IF(KTAB(K)/1000.EQ.2)VERB=KTAB(K)-2000                             ADVENT    583
                                                                         ADVENT    584
      DO 1994 K=1,RTXSIZ                                                 ADVENT    585
      J=RTXSIZ+1-K                                                       ADVENT    586
      IF(RTEXT(J).NE.0)GO TO 1993                                        ADVENT    587
1994  CONTINUE                                                           ADVENT    588
                                                                         ADVENT    589
1993  DO 1992 K=1,MAGSIZ                                                 ADVENT    590
      I=MAGSIZ+1-K                                                       ADVENT    591
      IF(MTEXT(I).NE.0)GO TO 1991                                        ADVENT    592
1992  CONTINUE                                                           ADVENT    593
                                                                         ADVENT    594
1991  K=100                                                              ADVENT    595
      PRINT 1999,LINUSE,LINSIZ,TRVS,TRVSIZ,TABNDX,TABSIZ,KK              ADVENT    596
     +,LOCSIZ,OBJ,K,VERB,VRBSIZ,J,RTXSIZ,CLSSES,CLSMAX                   ADVENT    597
     +,HNTMAX,HNTSIZ,I,MAGSIZ                                            ADVENT    598
1999  FORMAT(1H ,* TABLE SPACE USED:*/,                                  ADVENT    599
     +1H ,I6,* OF *,I6,* WORDS OF MESSAGES*/                             ADVENT    600
     +1H ,I6,* OF *,I6,* TRAVEL OPTIONS*/                                ADVENT    601
     +1H ,I6,* OF *,I6,* VOCABULARY WORDS*/                              ADVENT    602
     +1H ,I6,* OF *,I6,* LOCATIONS*/                                     ADVENT    603
     +1H ,I6,* OF *,I6,* OBJECTS*/                                       ADVENT    604
     +1H ,I6,* OF *,I6,* ACTION VERBS*/                                  ADVENT    605
     +1H ,I6,* OF *,I6,* RTEXT MESSAGES*/                                ADVENT    606
     +1H ,I6,* OF *,I6,* CLASS MESSAGES*/                                ADVENT    607
     +1H ,I6,* OF *,I6,* HINTS*/                                         ADVENT    608
     +1H ,I6,* OF *,I6,* MAGIC MESSAGES*/                                ADVENT    609
     +)                                                                  ADVENT    610
                                                                         ADVENT    611
C  FINALLY, SINCE WE*RE CLEARLY SETTING THINGS UP FOR THE FIRST TIME...  ADVENT    612
                                                                         ADVENT    613
      CALL POOF                                                          ADVENT    614
      GO TO 1
      
C   COME HERE IF A WIZARD HAS ENTERED MAGIC MODE.  WHEN WE'RE
C   DONE WITH MAGIC MODE, WE WANT TO START THE GAME FROM THE
C   'WELCOME TO ADVENTURE' POINT.
      
100   CALL MAINT
      CALL CONNEC(5LINPUT)
      CALL CONNEC(6LOUTPUT)
C   START-UP, DWARF STUFF                                                ADVENT    615
                                                                         ADVENT    616
1     DEMO=START(0)                                                      ADVENT    617
      CALL MOTD(.FALSE.)                                                 ADVENT    618
      I=RAN(1)                                                           ADVENT    619
      HINTED(3)=YES(65,1,0)                                              ADVENT    620
      NEWLOC=1                                                           ADVENT    621
      SETUP=3                                                            ADVENT    622
      LIMIT=330                                                          ADVENT    623
      IF(HINTED(3))LIMIT=1000                                            ADVENT    624
                                                                         ADVENT    625
C  CAN*T LEAVE CAVE ONCE IT*S CLOSING (EXCEPT BY MAIN OFFICE).           ADVENT    626
                                                                         ADVENT    627
2     IF(NEWLOC.GE.9.OR.NEWLOC.EQ.0.OR..NOT.CLOSNG)GO TO 71              ADVENT    628
      CALL RSPEAK(130)                                                   ADVENT    629
      NEWLOC=LOC                                                         ADVENT    630
      IF(.NOT.PANIC)CLOCK2=15                                            ADVENT    631
      PANIC=.TRUE.                                                       ADVENT    632
                                                                         ADVENT    633
C  SEE IF A DWARF HAS SEEN HIM AND HAS COME FROM WHERE HE WANTS TO GO.   ADVENT    634
C  THE DWARF*S BLOCKING HIS WAY.  IF COMING FROM PLACE FORBIDDEN TO PIRA ADVENT    635
C  (DWARVES ROOTED IN PLACE) LET HIM GET OUT (AND ATTACKED).             ADVENT    636
                                                                         ADVENT    637
71    IF(NEWLOC.EQ.LOC)GO TO 74                                          ADVENT    638
      IF(BITSET(LOC,3)) GOTO 74                                          ADVENT    639
      IF(FORCED(LOC)) GOTO 74                                            ADVENT    640
      DO 73 I=1,5                                                        ADVENT    641
      IF(ODLOC(I).NE.NEWLOC.OR..NOT.DSEEN(I))GO TO 73                    ADVENT    642
      NEWLOC=LOC                                                         ADVENT    643
      CALL RSPEAK(2)                                                     ADVENT    644
      GO TO 74                                                           ADVENT    645
73    CONTINUE                                                           ADVENT    646
74    LOC=NEWLOC                                                         ADVENT    647
                                                                         ADVENT    648
C  DWARF STUFF.  SEE EARLIER COMMENTS FOR DESCRIPTION OF VARIABLES.  REM ADVENT    649
C  SIXTH DWARF IS PIRATE AND IS THUS VERY DIFFERENT EXCEPT FOR MOTION RU ADVENT    650
                                                                         ADVENT    651
C  FIRST OFF, DON*T LET THE DWARVES FOLLOW HIM INTO A PIT OR A WALL.  AC ADVENT    652
C  THE WHOLE MESS THE FIRST TIME HE GETS AS FAR AS THE HALL OF MISTS (LO ADVENT    653
C  IF NEWLOC IS FORBIDDEN TO PIRATE (IN PARTICULAR, IF IT*S BEYOND THE T ADVENT    654
C  BRIDGE), BYPASS DWARF STUFF.  THAT WAY PIRATE CAN*T STEAL RETURN TOLL ADVENT    655
C  DWARVES CAN*T MEET THE BEAR.  ALSO MEANS DWARVES WON*T FOLLOW HIM INT ADVENT    656
C  END IN MAZE, BUT C*EST LA VIE.  THEY*LL WAIT FOR HIM OUTSIDE THE DEAD ADVENT    657
                                                                         ADVENT    658
      IF(LOC.EQ.0.OR.FORCED(LOC).OR.BITSET(NEWLOC,3))GO TO 2000          ADVENT    659
      IF(DFLAG.NE.0)GO TO 6000                                           ADVENT    660
      IF(LOC.GE.15)DFLAG=1                                               ADVENT    661
      GO TO 2000                                                         ADVENT    662
                                                                         ADVENT    663
C  WHEN WE ENCOUNTER THE FIRST DWARF, WE KILL 0, 1, OR 2 OF THE 5 DWARVE ADVENT    664
C  ANY OF THE SURVIVORS IS AT LOC, REPLACE HIM WITH THE ALTERNATE.       ADVENT    665
                                                                         ADVENT    666
6000  IF(DFLAG.NE.1)GO TO 6010                                           ADVENT    667
      IF(LOC.LT.15.OR.PCT(95))GO TO 2000                                 ADVENT    668
      DFLAG=2                                                            ADVENT    669
      DO 6001 I=1,2                                                      ADVENT    670
      J=1+RAN(5)                                                         ADVENT    671
C  IF SAVED NOT = -1, HE BYPASSED THE "START" CALL.                      ADVENT    672
6001  IF(PCT(50).AND.SAVED.EQ.-1)DLOC(J)=0                               ADVENT    673
      DO 6002 I=1,5                                                      ADVENT    674
      IF(DLOC(I).EQ.LOC)DLOC(I)=DALTLC                                   ADVENT    675
6002  ODLOC(I)=DLOC(I)                                                   ADVENT    676
      CALL RSPEAK(3)                                                     ADVENT    677
      CALL DROP(AXE,LOC)                                                 ADVENT    678
      GO TO 2000                                                         ADVENT    679
                                                                         ADVENT    680
C  THINGS ARE IN FULL SWING.  MOVE EACH DWARF AT RANDOM, EXCEPT IF HE*S  ADVENT    681
C  HE STICKS WITH US.  DWARVES NEVER  GO TO  LOCS <15.  IF WANDERING AT  ADVENT    682
C  THEY DON*T BACK UP UNLESS THERE*S NO ALTERNATIVE.  IF THEY DON*T HAVE ADVENT    683
C  MOVE, THEY ATTACK.  AND, OF COURSE, DEAD DWARVES DON*T DO MUCH OF ANY ADVENT    684
                                                                         ADVENT    685
6010  DTOTAL=0                                                           ADVENT    686
      ATTACK=0                                                           ADVENT    687
      STICK=0                                                            ADVENT    688
      DO 6030 I=1,6                                                      ADVENT    689
      IF(DLOC(I).EQ.0)GO TO 6030                                         ADVENT    690
      J=1                                                                ADVENT    691
      KK=DLOC(I)                                                         ADVENT    692
      KK=KEY(KK)                                                         ADVENT    693
      IF(KK.EQ.0)GO TO 6016                                              ADVENT    694
6012  NEWLOC=MOD(IABS(TRAVEL(KK))/1000,1000)                             ADVENT    695
      IF(NEWLOC.GT.300.OR.NEWLOC.LT.15.OR.NEWLOC.EQ.ODLOC(I)             ADVENT    696
     +.OR.(J.GT.1.AND.NEWLOC.EQ.TK(J-1)).OR.J.GE.20                      ADVENT    697
     +.OR.NEWLOC.EQ.DLOC(I).OR.FORCED(NEWLOC)                            ADVENT    698
     +.OR.(I.EQ.6.AND.BITSET(NEWLOC,3))                                  ADVENT    699
     +.OR.IABS(TRAVEL(KK))/1000000.EQ.100)GO TO 6014                     ADVENT    700
      TK(J)=NEWLOC                                                       ADVENT    701
      J=J+1                                                              ADVENT    702
6014  KK=KK+1                                                            ADVENT    703
      IF(TRAVEL(KK-1).GE.0)GO TO 6012                                    ADVENT    704
6016  TK(J)=ODLOC(I)                                                     ADVENT    705
      IF(J.GE.2)J=J-1                                                    ADVENT    706
      J=1+RAN(J)                                                         ADVENT    707
      ODLOC(I)=DLOC(I)                                                   ADVENT    708
      DLOC(I)=TK(J)                                                      ADVENT    709
      DSEEN(I)=(DSEEN(I).AND.LOC.GE.15)                                  ADVENT    710
     +.OR.(DLOC(I).EQ.LOC.OR.ODLOC(I).EQ.LOC)                            ADVENT    711
      IF(.NOT.DSEEN(I))GO TO 6030                                        ADVENT    712
      DLOC(I)=LOC                                                        ADVENT    713
      IF(I.NE.6)GO TO 6027                                               ADVENT    714
                                                                         ADVENT    715
C  THE PIRATE*S SPOTTED HIM.  HE LEAVES HIM ALONE ONCE WE*VE FOUND CHEST ADVENT    716
C  K COUNTS IF A TREASURE IS HERE.  IF NOT, AND TALLY=TALLY2 PLUS ONE FO ADVENT    717
C  AN UNSEEN CHEST, LET THE PIRATE BE SPOTTED.                           ADVENT    718
                                                                         ADVENT    719
      IF(LOC.EQ.CHLOC.OR.PROP(CHEST).GE.0)GO TO 6030                     ADVENT    720
      K=0                                                                ADVENT    721
      DO 6020 J=50,MAXTRS                                                ADVENT    722
C  PIRATE WON*T TAKE PYRAMID FROM PLOVER ROOM OR DARK ROOM (TOO EASY!).
      IF(J.EQ.PYRAM.AND.(LOC.EQ.PLAC(PYRAM)                              ADVENT    724
     +.OR.LOC.EQ.PLAC(EMRALD)))GO TO 6020                                ADVENT    725
      IF(TOTING(J))GO TO 6022                                            ADVENT    726
6020  IF(HERE(J))K=1                                                     ADVENT    727
      IF(TALLY.EQ.TALLY2+1.AND.K.EQ.0.AND.PLACE(CHEST).EQ.0              ADVENT    728
     +.AND.HERE(LAMP).AND.PROP(LAMP).EQ.1)GO TO 6025                     ADVENT    729
      IF(ODLOC(6).NE.DLOC(6).AND.PCT(20))CALL RSPEAK(127)                ADVENT    730
      GO TO 6030                                                         ADVENT    731
                                                                         ADVENT    732
6022  CALL RSPEAK(128)                                                   ADVENT    733
C  DON*T STEAL CHEST BACK FROM TROLL!
      IF(PLACE(MESSAG).EQ.0)CALL MOVE(CHEST,CHLOC)                       ADVENT    735
      CALL MOVE(MESSAG,CHLOC2)                                           ADVENT    736
      DO 6023 J=50,MAXTRS                                                ADVENT    737
      IF(J.EQ.PYRAM.AND.(LOC.EQ.PLAC(PYRAM)                              ADVENT    738
     +.OR.LOC.EQ.PLAC(EMRALD)))GO TO 6023                                ADVENT    739
      IF(AT(J).AND.FIXED(J).EQ.0)CALL CARRY(J,LOC)                       ADVENT    740
      IF(TOTING(J))CALL DROP(J,CHLOC)                                    ADVENT    741
6023  CONTINUE                                                           ADVENT    742
6024  DLOC(6)=CHLOC                                                      ADVENT    743
      ODLOC(6)=CHLOC                                                     ADVENT    744
      DSEEN(6)=.FALSE.                                                   ADVENT    745
      GO TO 6030                                                         ADVENT    746
                                                                         ADVENT    747
6025  CALL RSPEAK(186)                                                   ADVENT    748
      CALL MOVE(CHEST,CHLOC)                                             ADVENT    749
      CALL MOVE(MESSAG,CHLOC2)                                           ADVENT    750
      GO TO 6024                                                         ADVENT    751
                                                                         ADVENT    752
C  THIS THREATENING LITTLE DWARF IS IN THE ROOM WITH HIM!
                                                                         ADVENT    754
6027  DTOTAL=DTOTAL+1                                                    ADVENT    755
      IF(ODLOC(I).NE.DLOC(I))GO TO 6030                                  ADVENT    756
      ATTACK=ATTACK+1                                                    ADVENT    757
      IF(KNFLOC.GE.0)KNFLOC=LOC                                          ADVENT    758
      IF(RAN(1000).LT.95*(DFLAG-2))STICK=STICK+1                         ADVENT    759
6030  CONTINUE                                                           ADVENT    760
                                                                         ADVENT    761
C  NOW WE KNOW WHAT*S HAPPENING.  LET*S TELL THE POOR SUCKER ABOUT IT.   ADVENT    762
                                                                         ADVENT    763
      IF(DTOTAL.EQ.0)GO TO 2000                                          ADVENT    764
      IF(DTOTAL.EQ.1)GO TO 75                                            ADVENT    765
      PRINT 67,DTOTAL                                                    ADVENT    766
67    FORMAT(1H ,/* THERE ARE *,I1,* THREATENING LITTLE DWRAVES IN THE*, ADVENT    767
     +,* ROOM WITH YOU.*)                                                ADVENT    768
      GO TO 77                                                           ADVENT    769
75    CALL RSPEAK(4)                                                     ADVENT    770
77    IF(ATTACK.EQ.0)GO TO 2000                                          ADVENT    771
      IF(DFLAG.EQ.2)DFLAG=3                                              ADVENT    772
C  IF SAVED NOT = -1, HE BYPASSED THE "START" CALL.  DWARVES GET *VERY*  ADVENT    773
      IF(SAVED.NE.-1)DFLAG=20                                            ADVENT    774
      IF(ATTACK.EQ.1)GO TO 79                                            ADVENT    775
      PRINT 78,ATTACK                                                    ADVENT    776
78    FORMAT(1H ,/1H ,I1,* OF THEM THROW KNIVES AT YOU!*)
      K=6                                                                ADVENT    778
82    IF(STICK.GT.1)GO TO 83                                             ADVENT    779
      CALL RSPEAK(K+STICK)                                               ADVENT    780
      IF(STICK.EQ.0)GO TO 2000                                           ADVENT    781
      GO TO 84                                                           ADVENT    782
83    PRINT 68,STICK                                                     ADVENT    783
68    FORMAT(1H ,/1H ,I1,* OF THEM GET YOU!*)
84    OLDLC2=LOC                                                         ADVENT    785
      GO TO 99                                                           ADVENT    786
                                                                         ADVENT    787
79    CALL RSPEAK(5)                                                     ADVENT    788
      K=52                                                               ADVENT    789
      GOTO 82                                                            ADVENT    790
C   DESCRIBE THE CURRENT LOCATION AND (MAYBE) GET NEXT COMMAND.          ADVENT    791
                                                                         ADVENT    792
C  PRINT TEXT FOR CURRENT LOC.                                           ADVENT    793
                                                                         ADVENT    794
2000  IF(LOC.EQ.0)GO TO 99                                               ADVENT    795
      KK=STEXT(LOC)                                                      ADVENT    796
      IF(MOD(ABB(LOC),ABBNUM).EQ.0.OR.KK.EQ.0)KK=LTEXT(LOC)              ADVENT    797
      IF(FORCED(LOC).OR..NOT.DARK(0))GO TO 2001                          ADVENT    798
      IF(WZDARK.AND.PCT(35))GO TO 90                                     ADVENT    799
      KK=RTEXT(16)                                                       ADVENT    800
2001  IF(TOTING(BEAR))CALL RSPEAK(141)                                   ADVENT    801
      CALL SPEAK(KK)                                                     ADVENT    802
      K=1                                                                ADVENT    803
      IF(FORCED(LOC))GO TO 8                                             ADVENT    804
      IF(LOC.EQ.33.AND.PCT(25).AND..NOT.CLOSNG)CALL RSPEAK(8)            ADVENT    805
                                                                         ADVENT    806
C  PRINT OUT DESCRIPTIONS OF OBJECTS AT THIS LOCATION.  IF NOT CLOSING A ADVENT    807
C  PROPERTY VALUE IS NEGATIVE, TALLY OFF ANOTHER TREASURE.  RUG IS SPECI ADVENT    808
C  CASE; ONCE SEEN, ITS PROP IS 1 (DRAGON ON IT) TILL DRAGON IS KILLED.  ADVENT    809
C  SIMILARLY FOR CHAIN; PROP IS INITIALLY 1 (LOCKED TO BEAR).  THESE HAC ADVENT    810
C  ARE BECAUSE PROP=0 IS NEEDED TO GET FULL SCORE.                       ADVENT    811
                                                                         ADVENT    812
      IF(DARK(0))GO TO 2012                                              ADVENT    813
      ABB(LOC)=ABB(LOC)+1                                                ADVENT    814
      I=ATLOC(LOC)                                                       ADVENT    815
2004  IF(I.EQ.0)GO TO 2012                                               ADVENT    816
      OBJ=I                                                              ADVENT    817
      IF(OBJ.GT.100)OBJ=OBJ-100                                          ADVENT    818
      IF(OBJ.EQ.STEPS.AND.TOTING(NUGGET))GO TO 2008                      ADVENT    819
      IF(PROP(OBJ).GE.0)GO TO 2006                                       ADVENT    820
      IF(CLOSED)GO TO 2008                                               ADVENT    821
      PROP(OBJ)=0                                                        ADVENT    822
      IF(OBJ.EQ.RUG.OR.OBJ.EQ.CHAIN)PROP(OBJ)=1                          ADVENT    823
      TALLY=TALLY-1                                                      ADVENT    824
C  IF REMAINING TREASURES TOO ELUSIVE, ZAP HIS LAMP.                     ADVENT    825
      IF(TALLY.EQ.TALLY2.AND.TALLY.NE.0)LIMIT=MIN0(35,LIMIT)             ADVENT    826
2006  KK=PROP(OBJ)                                                       ADVENT    827
      IF(OBJ.EQ.STEPS.AND.LOC.EQ.FIXED(STEPS))KK=1                       ADVENT    828
      CALL PSPEAK(OBJ,KK)                                                ADVENT    829
2008  I=LINK(I)                                                          ADVENT    830
      GO TO 2004                                                         ADVENT    831
                                                                         ADVENT    832
2009  K=54                                                               ADVENT    833
2010  SPK=K                                                              ADVENT    834
2011  CALL RSPEAK(SPK)                                                   ADVENT    835
                                                                         ADVENT    836
2012  VERB=0                                                             ADVENT    837
      OBJ=0                                                              ADVENT    838
                                                                         ADVENT    839
C  CHECK IF THIS LOC IS ELIGIBLE FOR ANY HINTS.  IF BEEN HERE LONG ENOUG ADVENT    840
C  BRANCH TO HELP SECTION (ON LATER PAGE).  HINTS ALL COME BACK HERE EVE ADVENT    841
C  TO FINISH THE LOOP.  IGNORE "HINTS" < 4 (SPECIAL STUFF, SEE DATABASE  ADVENT    842
                                                                         ADVENT    843
2600  DO 2602 HINT=4,HNTMAX                                              ADVENT    844
      IF(HINTED(HINT))GO TO 2602                                         ADVENT    845
      IF(.NOT.BITSET(LOC,HINT))HINTLC(HINT)=-1                           ADVENT    846
      HINTLC(HINT)=HINTLC(HINT)+1                                        ADVENT    847
      IF(HINTLC(HINT).GE.HINTS(HINT,1))GO TO 40000                       ADVENT    848
2602  CONTINUE                                                           ADVENT    849
                                                                         ADVENT    850
C  KICK THE RANDOM NUMBER GENERATOR JUST TO ADD VARIETY TO THE CHASE.  A ADVENT    851
C  IF CLOSING TIME, CHECK FOR ANY OBJECTS BEING TOTED WITH PROP < 0 AND  ADVENT    852
C  THE PROP TO -1-PROP.  THIS WAY OBJECTS WON*T BE DESCRIBED UNTIL THEY* ADVENT    853
C  BEEN PICKED UP AND PUT DOWN SEPARATE FROM THEIR RESPECTIVE PILES.  DO ADVENT    854
C  TICK CLOCK1 UNLESS WELL INTO CAVE (AND NOT AT Y2).                    ADVENT    855
                                                                         ADVENT    856
      IF(.NOT.CLOSED)GO TO 2605                                          ADVENT    857
      IF(PROP(OYSTER).LT.0.AND.TOTING(OYSTER))                           ADVENT    858
     +CALL PSPEAK(OYSTER,1)                                              ADVENT    859
      DO 2604 I=1,100                                                    ADVENT    860
2604  IF(TOTING(I).AND.PROP(I).LT.0)PROP(I)=-1-PROP(I)                   ADVENT    861
2605  WZDARK=DARK(0)                                                     ADVENT    862
      IF(KNFLOC.GT.0.AND.KNFLOC.NE.LOC)KNFLOC=0                          ADVENT    863
      I=RAN(1)                                                           ADVENT    864
      CALL GETIN(WD1,WD1X,WD2,WD2X)                                      ADVENT    865
                                                                         ADVENT    866
C  EVERY INPUT, CHECK "FOOBAR" FLAG.  IF ZERO, NOTHING*S GOING ON.  IF P ADVENT    867
C  MAKE NEG.  IF NEG, HE SKIPPED A WORD, SO MAKE IT ZERO.                ADVENT    868
                                                                         ADVENT    869
2608  FOOBAR=MIN0(0,-FOOBAR)                                             ADVENT    870
      IF(TURNS.EQ.0.AND.WD1.EQ.5HMAGIC.AND.WD2.EQ.4HMODE)GO TO 100
      TURNS=TURNS+1                                                      ADVENT    872
      IF(DEMO.AND.TURNS.GE.SHORT)GO TO 13000                             ADVENT    873
      IF(VERB.EQ.SAY.AND.WD2.NE.0)VERB=0                                 ADVENT    874
      IF(VERB.EQ.SAY)GO TO 4090                                          ADVENT    875
      IF(TALLY.EQ.0.AND.LOC.GE.15.AND.LOC.NE.33)CLOCK1=CLOCK1-1          ADVENT    876
      IF(CLOCK1.EQ.0)GO TO 10000                                         ADVENT    877
      IF(CLOCK1.LT.0)CLOCK2=CLOCK2-1                                     ADVENT    878
      IF(CLOCK2.EQ.0)GO TO 11000                                         ADVENT    879
      IF(PROP(LAMP).EQ.1)LIMIT=LIMIT-1                                   ADVENT    880
      IF(LIMIT.LE.30.AND.HERE(BATTER).AND.PROP(BATTER).EQ.0              ADVENT    881
     +.AND.HERE(LAMP))GO TO 12000                                        ADVENT    882
      IF(LIMIT.EQ.0)GO TO 12400                                          ADVENT    883
      IF(LIMIT.LT.0.AND.LOC.LE.8)GO TO 12600                             ADVENT    884
      IF(LIMIT.LE.30)GO TO 12200                                         ADVENT    885
19999 K=43                                                               ADVENT    886
      IF(LIQLOC(LOC).EQ.WATER)K=70                                       ADVENT    887
      IF(WD1.EQ.5HENTER.AND.(WD2.EQ.5HSTREA.OR.WD2.EQ.5HWATER))          ADVENT    888
     +GO TO 2010                                                         ADVENT    889
      IF(WD1.EQ.5HENTER.AND.WD2.NE.0)GO TO 2800                          ADVENT    890
      IF((WD1.NE.5HWATER.AND.WD1.NE.3HOIL)                               ADVENT    891
     +.OR.(WD2.NE.5HPLANT.AND.WD2.NE.4HDOOR))GO TO 2610                  ADVENT    892
      IF(AT(VOCAB(WD2,1)))WD2=4HPOUR                                     ADVENT    893
2610  IF(WD1.NE.4HWEST)GO TO 2630                                        ADVENT    894
      IWEST=IWEST+1                                                      ADVENT    895
      IF(IWEST.EQ.10)CALL RSPEAK(17)                                     ADVENT    896
2630  I=VOCAB(WD1,-1)                                                    ADVENT    897
      IF(I.EQ.-1)GO TO 3000                                              ADVENT    898
      K=MOD(I,1000)                                                      ADVENT    899
      KQ=I/1000+1                                                        ADVENT    900
      GO TO (8,5000,4000,2010)KQ                                         ADVENT    901
      CALL BUG(22)                                                       ADVENT    902
                                                                         ADVENT    903
C  GET SECOND WORD FOR ANALYSIS.                                         ADVENT    904
                                                                         ADVENT    905
2800  WD1=WD2                                                            ADVENT    906
      WD1X=WD2X                                                          ADVENT    907
      WD2=0                                                              ADVENT    908
      GO TO 2610                                                         ADVENT    909
                                                                         ADVENT    910
C  GEE, I DON*T UNDERSTAND.                                              ADVENT    911
                                                                         ADVENT    912
3000  SPK=60                                                             ADVENT    913
      IF(PCT(20)) SPK=61                                                 ADVENT    914
      IF(PCT(20)) SPK=13                                                 ADVENT    915
      CALL RSPEAK(SPK)                                                   ADVENT    916
      GO TO 2600                                                         ADVENT    917
                                                                         ADVENT    918
C  ANALYSE A VERB.  REMEMBER WHAT IT WAS, GO BACK FOR OBJECT IF SECOND W ADVENT    919
C  UNLESS VERB IS "SAY", WHICH SNARFS ARBITRARY SECOND WORD.             ADVENT    920
                                                                         ADVENT    921
4000  VERB=K                                                             ADVENT    922
      SPK=ACTSPK(VERB)                                                   ADVENT    923
      IF(WD2.NE.0.AND.VERB.NE.SAY)GO TO 2800                             ADVENT    924
      IF(VERB.EQ.SAY)OBJ=WD2                                             ADVENT    925
      IF(OBJ.NE.0)GO TO 4090                                             ADVENT    926
                                                                         ADVENT    927
C  ANALYSE AN INTRANSITIVE VERB (IE, NO OBJECT GIVEN YET).               ADVENT    928
                                                                         ADVENT    929
4080  GO TO(8010,8000,8000,8040,2009,8040,9070,9080,8000,8000,           ADVENT    930
     +2011,9120,9130,8140,9150,8000,8000,8180,8000,8200,                 ADVENT    931
     +8000,9220,9230,8240,8250,8260,8270,8000,8000,8300,                 ADVENT    932
     +8310)VERB                                                          ADVENT    933
C            TAKE DROP  SAY OPEN NOTH LOCK   ON  OFF WAVE CALM           ADVENT    934
C            WALK KILL POUR  EAT DRNK  RUB TOSS QUIT FIND INVN           ADVENT    935
C            FEED FILL BLST SCOR  FOO  BRF READ BREK WAKE SUSP           ADVENT    936
C            HOUR                                                        ADVENT    937
      CALL BUG(23)                                                       ADVENT    938
                                                                         ADVENT    939
C  ANALYSE A TRANSITIVE VERB.                                            ADVENT    940
                                                                         ADVENT    941
4090  GO TO(9010,9020,9030,9040,2009,9040,9070,9080,9090,2011,           ADVENT    942
     +2011,9120,9130,9140,9150,9160,9170,2011,9190,9190,                 ADVENT    943
     +9210,9220,9230,2011,2011,2011,9270,9280,9290,2011,                 ADVENT    944
     +2011)VERB                                                          ADVENT    945
C            TAKE DROP  SAY OPEN NOTH LOCK   ON  OFF WAVE CALM           ADVENT    946
C            WALK KILL POUR  EAT DRNK  RUB TOSS QUIT FIND INVN           ADVENT    947
C            FEED FILL BLST SCOR  FOO  BRF READ BREK WAKE SUSP           ADVENT    948
C            HOUR                                                        ADVENT    949
      CALL BUG(24)                                                       ADVENT    950
                                                                         ADVENT    951
C  ANALYSE AN OBJECT WORD.  SEE IF THE THING IS HERE, WHETHER WE*VE GOT  ADVENT    952
C  YET, AND SO ON.  OBJECT MUST BE HERE UNLESS VERB IS "FIND" OR "INVENT ADVENT    953
C  (AND NO NEW VERB YET TO BE ANALYSED).  WATER AND OIL ARE ALSO FUNNY,  ADVENT    954
C  THEY ARE NEVER ACTUALLY DROPPED AT ANY LOCATION, BUT MIGHT BE HERE IN ADVENT    955
C  THE BOTTLE OR AS A FEATURE OF THE LOCATION.                           ADVENT    956
                                                                         ADVENT    957
5000  OBJ=K                                                              ADVENT    958
      IF(FIXED(K).NE.LOC.AND..NOT.HERE(K))GO TO 5100                     ADVENT    959
5010  IF(WD2.NE.0)GO TO 2800                                             ADVENT    960
      IF(VERB.NE.0)GO TO 4090                                            ADVENT    961
      CALL A5TOA1(WD1,WD1X,1H?,TK,K)                                     ADVENT    962
      PRINT 5015,(TK(I),I=1,K)                                           ADVENT    963
5015  FORMAT(1H ,/* WHAT DO YOU WANT TO DO WITH THE *,20A1)              ADVENT    964
      GO TO 2600                                                         ADVENT    965
                                                                         ADVENT    966
5100  IF(K.NE.GRATE)GO TO 5110                                           ADVENT    967
      IF(LOC.EQ.1.OR.LOC.EQ.4.OR.LOC.EQ.7)K=DPRSSN                       ADVENT    968
      IF(LOC.GT.9.AND.LOC.LT.15)K=ENTRNC                                 ADVENT    969
      IF(K.NE.GRATE)GO TO 8                                              ADVENT    970
5110  IF(K.NE.DWARF)GO TO 5120                                           ADVENT    971
      DO 5112 I=1,5                                                      ADVENT    972
      IF(DLOC(I).EQ.LOC.AND.DFLAG.GE.2)GO TO 5010                        ADVENT    973
5112  CONTINUE                                                           ADVENT    974
5120  IF((LIQ(0).EQ.K.AND.HERE(BOTTLE)).OR.K.EQ.LIQLOC(LOC))GO TO 5010   ADVENT    975
      IF(OBJ.NE.PLANT.OR..NOT.AT(PLANT).OR.PROP(PLANT2)                  ADVENT    976
     +.EQ.0) GOTO 5130                                                   ADVENT    977
      OBJ=PLANT2                                                         ADVENT    978
      GO TO 5010                                                         ADVENT    979
5130  IF(OBJ.NE.KNIFE.OR.KNFLOC.NE.LOC)GO TO 5140                        ADVENT    980
      KNFLOC=-1                                                          ADVENT    981
      SPK=116                                                            ADVENT    982
      GO TO 2011                                                         ADVENT    983
5140  IF(OBJ.NE.ROD.OR..NOT.HERE(ROD2))GO TO 5190                        ADVENT    984
      OBJ=ROD2                                                           ADVENT    985
      GO TO 5010                                                         ADVENT    986
5190  IF((VERB.EQ.FIND.OR.VERB.EQ.INVENT).AND.WD2.EQ.0)GO TO 5010        ADVENT    987
      CALL A5TOA1(WD1,WD1X,5HHERE.,TK,K)                                 ADVENT    988
      PRINT 5199,(TK(I),I=1,K)                                           ADVENT    989
5199  FORMAT(1H ,/* I SEE NO *,20A1)                                     ADVENT    990
      GO TO 2012                                                         ADVENT    991
C   FIGURE OUT THE NEW LOCATION                                          ADVENT    992
C                                                                        ADVENT    993
C  GIVEN THE CURRENT LOCATION IN "LOC", AND A MOTION VERB NUMBER IN "K", ADVENT    994
C  THE NEW LOCATION IN "NEWLOC".  THE CURRENT LOC IS SAVED IN "OLDLOC" I ADVENT    995
C  HE WANTS TO RETREAT.  THE CURRENT OLDLOC IS SAVED IN OLDLC2, IN CASE  ADVENT    996
C  DIES.  (IF HE DOES, NEWLOC WILL BE LIMBO, AND OLDLOC WILL BE WHAT KIL ADVENT    997
C  HIM, SO WE NEED OLDLC2, WHICH IS THE LAST PLACE HE WAS SAFE.)         ADVENT    998
                                                                         ADVENT    999
8     KK=KEY(LOC)                                                        ADVENT   1000
      NEWLOC=LOC                                                         ADVENT   1001
      IF(KK.EQ.0)CALL BUG(26)                                            ADVENT   1002
      IF(K.EQ.NULL)GO TO 2                                               ADVENT   1003
      IF(K.EQ.BACK)GO TO 20                                              ADVENT   1004
      IF(K.EQ.LOOK)GO TO 30                                              ADVENT   1005
      IF(K.EQ.CAVE)GO TO 40                                              ADVENT   1006
      OLDLC2=OLDLOC                                                      ADVENT   1007
      OLDLOC=LOC                                                         ADVENT   1008
                                                                         ADVENT   1009
9     LL=IABS(TRAVEL(KK))                                                ADVENT   1010
      IF(MOD(LL,1000).EQ.1.OR.MOD(LL,1000).EQ.K)GO TO 10                 ADVENT   1011
      IF(TRAVEL(KK).LT.0)GO TO 50                                        ADVENT   1012
      KK=KK+1                                                            ADVENT   1013
      GO TO 9                                                            ADVENT   1014
                                                                         ADVENT   1015
10    LL=LL/1000                                                         ADVENT   1016
11    NEWLOC=LL/1000                                                     ADVENT   1017
      K=MOD(NEWLOC,100)                                                  ADVENT   1018
      IF(NEWLOC.LE.300)GO TO 13                                          ADVENT   1019
      IF(PROP(K).NE.NEWLOC/100-3)GO TO 16                                ADVENT   1020
12    IF(TRAVEL(KK).LT.0)CALL BUG(25)                                    ADVENT   1021
      KK=KK+1                                                            ADVENT   1022
      NEWLOC=IABS(TRAVEL(KK))/1000                                       ADVENT   1023
      IF(NEWLOC.EQ.LL)GO TO 12                                           ADVENT   1024
      LL=NEWLOC                                                          ADVENT   1025
      GO TO 11                                                           ADVENT   1026
                                                                         ADVENT   1027
13    IF(NEWLOC.LE.100)GO TO 14                                          ADVENT   1028
      IF(TOTING(K).OR.(NEWLOC.GT.200.AND.AT(K)))GO TO 16                 ADVENT   1029
      GO TO 12                                                           ADVENT   1030
                                                                         ADVENT   1031
14    IF(NEWLOC.NE.0.AND..NOT.PCT(NEWLOC))GO TO 12                       ADVENT   1032
16    NEWLOC=MOD(LL,1000)                                                ADVENT   1033
      IF(NEWLOC.LE.300)GO TO 2                                           ADVENT   1034
      IF(NEWLOC.LE.500)GO TO 30000                                       ADVENT   1035
      CALL RSPEAK(NEWLOC-500)                                            ADVENT   1036
      NEWLOC=LOC                                                         ADVENT   1037
      GO TO 2                                                            ADVENT   1038
                                                                         ADVENT   1039
C  SPECIAL MOTIONS COME HERE.  LABELLING CONVENTION: STATEMENT NUMBERS N ADVENT   1040
C  (XX=00-99) ARE USED FOR SPECIAL CASE NUMBER NNN (NNN=301-500).        ADVENT   1041
                                                                         ADVENT   1042
30000 NEWLOC=NEWLOC-300                                                  ADVENT   1043
      GO TO (30100,30200,30300)NEWLOC                                    ADVENT   1044
      CALL BUG(20)                                                       ADVENT   1045
                                                                         ADVENT   1046
C  TRAVEL 301.  PLOVER-ALCOVE PASSAGE.  CAN CARRY ONLY EMERALD.  NOTE: T ADVENT   1047
C  TABLE MUST INCLUDE "USELESS" ENTRIES GOING THROUGH PASSAGE, WHICH CAN ADVENT   1048
C  BE USED FOR ACTUAL MOTION, BUT CAN BE SPOTTED BY "GO BACK".           ADVENT   1049
                                                                         ADVENT   1050
30100 NEWLOC=99+100-LOC                                                  ADVENT   1051
      IF(HOLDNG.EQ.0.OR.(HOLDNG.EQ.1.AND.TOTING(EMRALD)))GO TO 2         ADVENT   1052
      NEWLOC=LOC                                                         ADVENT   1053
      CALL RSPEAK(117)                                                   ADVENT   1054
      GO TO 2                                                            ADVENT   1055
                                                                         ADVENT   1056
C  TRAVEL 302.  PLOVER TRANSPORT.  DROP THE EMERALD (ONLY USE SPECIAL TR ADVENT   1057
C  TOTING IT), SO HE*S FORCED TO USE THE PLOVER-PASSAGE TO GET IT OUT.   ADVENT   1058
C  DROPPED IT, GO BACK AND PRETEND HE WASN*T CARRYING IT AFTER ALL.      ADVENT   1059
                                                                         ADVENT   1060
30200 CALL DROP(EMRALD,LOC)                                              ADVENT   1061
      GO TO 12                                                           ADVENT   1062
                                                                         ADVENT   1063
C  TRAVEL 303.  TROLL BRIDGE.  MUST BE DONE ONLY AS SPECIAL MOTION SO TH ADVENT   1064
C  DWARVES WON*T WANDER ACROSS AND ENCOUNTER THE BEAR.  (THEY WON*T FOLL ADVENT   1065
C  PLAYER THERE BECAUSE THAT REGION IS FORBIDDEN TO THE PIRATE.)  IF     ADVENT   1066
C  PROP(TROLL)=1, HE*S CROSSED SINCE PAYING, SO STEP OUT AND BLOCK HIM.  ADVENT   1067
C  (STANDARD TRAVEL ENTRIES CHECK FOR PROP(TROLL)=0.)  SPECIAL STUFF FOR ADVENT   1068
                                                                         ADVENT   1069
30300 IF(PROP(TROLL).NE.1)GO TO 30310                                    ADVENT   1070
      CALL PSPEAK(TROLL,1)                                               ADVENT   1071
      PROP(TROLL)=0                                                      ADVENT   1072
      CALL MOVE(TROLL2,0)                                                ADVENT   1073
      CALL MOVE(TROLL2+100,0)                                            ADVENT   1074
      CALL MOVE(TROLL,PLAC(TROLL))                                       ADVENT   1075
      CALL MOVE(TROLL+100,FIXD(TROLL))                                   ADVENT   1076
      CALL JUGGLE(CHASM)                                                 ADVENT   1077
      NEWLOC=LOC                                                         ADVENT   1078
      GO TO 2                                                            ADVENT   1079
                                                                         ADVENT   1080
30310 NEWLOC=PLAC(TROLL)+FIXD(TROLL)-LOC                                 ADVENT   1081
      IF(PROP(TROLL).EQ.0)PROP(TROLL)=1                                  ADVENT   1082
      IF(.NOT.TOTING(BEAR))GO TO 2                                       ADVENT   1083
      CALL RSPEAK(162)                                                   ADVENT   1084
      PROP(CHASM)=1                                                      ADVENT   1085
      PROP(TROLL)=2                                                      ADVENT   1086
      CALL DROP(BEAR,NEWLOC)                                             ADVENT   1087
      FIXED(BEAR)=-1                                                     ADVENT   1088
      PROP(BEAR)=3                                                       ADVENT   1089
      IF(PROP(SPICES).LT.0)TALLY2=TALLY2+1                               ADVENT   1090
      OLDLC2=NEWLOC                                                      ADVENT   1091
      GO TO 99                                                           ADVENT   1092
                                                                         ADVENT   1093
C  END OF SPECIALS.                                                      ADVENT   1094
                                                                         ADVENT   1095
C  HANDLE "GO BACK".  LOOK FOR VERB WHICH GOES FROM LOC TO OLDLOC, OR TO ADVENT   1096
C  IF OLDLOC HAS FORCED-MOTION.  K2 SAVES ENTRY -> FORCED LOC -> PREVIOU ADVENT   1097
                                                                         ADVENT   1098
20    K=OLDLOC                                                           ADVENT   1099
      IF(FORCED(K))K=OLDLC2                                              ADVENT   1100
      OLDLC2=OLDLOC                                                      ADVENT   1101
      OLDLOC=LOC                                                         ADVENT   1102
      K2=0                                                               ADVENT   1103
      IF(K.NE.LOC)GO TO 21                                               ADVENT   1104
      CALL RSPEAK(91)                                                    ADVENT   1105
      GO TO 2                                                            ADVENT   1106
                                                                         ADVENT   1107
21    LL=MOD((IABS(TRAVEL(KK))/1000),1000)                               ADVENT   1108
      IF(LL.EQ.K)GO TO 25                                                ADVENT   1109
      IF(LL.GT.300)GO TO 22                                              ADVENT   1110
      J=KEY(LL)                                                          ADVENT   1111
      IF(FORCED(LL).AND.MOD((IABS(TRAVEL(J))/1000),1000).EQ.K)K2=KK      ADVENT   1112
22    IF(TRAVEL(KK).LT.0)GO TO 23                                        ADVENT   1113
      KK=KK+1                                                            ADVENT   1114
      GO TO 21                                                           ADVENT   1115
                                                                         ADVENT   1116
23    KK=K2                                                              ADVENT   1117
      IF(KK.NE.0)GO TO 25                                                ADVENT   1118
      CALL RSPEAK(140)                                                   ADVENT   1119
      GO TO 2                                                            ADVENT   1120
                                                                         ADVENT   1121
25    K=MOD(IABS(TRAVEL(KK)),1000)                                       ADVENT   1122
      KK=KEY(LOC)                                                        ADVENT   1123
      GO TO 9                                                            ADVENT   1124
                                                                         ADVENT   1125
C  LOOK.  CAN*T GIVE MORE DETAIL.  PRETEND IT WASN*T DARK (THOUGH IT MAY ADVENT   1126
C  BE DARK) SO HE WON*T FALL INTO A PIT WHILE STARING INTO THE GLOOM.    ADVENT   1127
                                                                         ADVENT   1128
30    IF(DETAIL.LT.3)CALL RSPEAK(15)                                     ADVENT   1129
      DETAIL=DETAIL+1                                                    ADVENT   1130
      WZDARK=.FALSE.                                                     ADVENT   1131
      ABB(LOC)=0                                                         ADVENT   1132
      GO TO 2                                                            ADVENT   1133
                                                                         ADVENT   1134
C  CAVE.  DIFFERENT MESSAGES DEPENDING ON WHETHER ABOVE GROUND.          ADVENT   1135
                                                                         ADVENT   1136
40    IF(LOC.LT.8)CALL RSPEAK(57)                                        ADVENT   1137
      IF(LOC.GE.8)CALL RSPEAK(58)                                        ADVENT   1138
      GO TO 2                                                            ADVENT   1139
                                                                         ADVENT   1140
C  NON-APPLICABLE MOTION.  VARIOUS MESSAGES DEPENDING ON WORD GIVEN.     ADVENT   1141
                                                                         ADVENT   1142
50    SPK=12                                                             ADVENT   1143
      IF(K.GE.43.AND.K.LE.50)SPK=9                                       ADVENT   1144
      IF(K.EQ.29.OR.K.EQ.30)SPK=9                                        ADVENT   1145
      IF(K.EQ.7.OR.K.EQ.36.OR.K.EQ.37)SPK=10                             ADVENT   1146
      IF(K.EQ.11.OR.K.EQ.19)SPK=11                                       ADVENT   1147
      IF(VERB.EQ.FIND.OR.VERB.EQ.INVENT)SPK=59                           ADVENT   1148
      IF(K.EQ.62.OR.K.EQ.65)SPK=42                                       ADVENT   1149
      IF(K.EQ.17)SPK=80                                                  ADVENT   1150
      CALL RSPEAK(SPK)                                                   ADVENT   1151
      GO TO 2                                                            ADVENT   1152
C   "YOU*RE DEAD, JIM."                                                  ADVENT   1153
C                                                                        ADVENT   1154
C  IF THE CURRENT LOC IS ZERO, IT MEANS THE CLOWN GOT HIMSELF KILLED.  W ADVENT   1155
C  ALLOW THIS MAXDIE TIMES.  MAXDIE IS AUTOMATICALLY SET BASED ON THE NU ADVENT   1156
C  SNIDE MESSAGES AVAILABLE.  EACH DEATH RESULTS IN A MESSAGE (81, 83, E ADVENT   1157
C  WHICH OFFERS REINCARNATION; IF ACCEPTED, THIS RESULTS IN MESSAGE 82,  ADVENT   1158
C  ETC.  THE LAST TIME, IF HE WANTS ANOTHER CHANCE, HE GETS A SNIDE REMA ADVENT   1159
C  WE EXIT.  WHEN REINCARNATED, ALL OBJECTS BEING CARRIED GET DROPPED AT ADVENT   1160
C  (PRESUMABLY THE LAST PLACE PRIOR TO BEING KILLED) WITHOUT CHANGE OF P ADVENT   1161
C  THE LOOP RUNS BACKWARDS TO ASSURE THAT THE BIRD IS DROPPED BEFORE THE ADVENT   1162
C  (THIS KLUGE COULD BE CHANGED ONCE WE*RE SURE ALL REFERENCES TO BIRD A ADVENT   1163
C  ARE DONE BY KEYWORDS.)  THE LAMP IS A SPECIAL CASE (IT WOULDN*T DO TO ADVENT   1164
C  IT IN THE CAVE).  IT IS TURNED OFF AND LEFT OUTSIDE THE BUILDING (ONL ADVENT   1165
C  WAS CARRYING IT, OF COURSE).  HE HIMSELF IS LEFT INSIDE THE BUILDING  ADVENT   1166
C  HEAVEN HELP HIM IF HE TRIES TO XYZZY BACK INTO THE CAVE WITHOUT THE L ADVENT   1167
C  OLDLOC IS ZAPPED SO HE CAN*T JUST "RETREAT".                          ADVENT   1168
                                                                         ADVENT   1169
C  THE EASIEST WAY TO GET KILLED IS TO FALL INTO A PIT IN PITCH DARKNESS ADVENT   1170
                                                                         ADVENT   1171
90    CALL RSPEAK(23)                                                    ADVENT   1172
      OLDLC2=LOC                                                         ADVENT   1173
                                                                         ADVENT   1174
C  OKAY, HE*S DEAD.  LET*S GET ON WITH IT.                               ADVENT   1175
                                                                         ADVENT   1176
99    IF(CLOSNG)GO TO 95                                                 ADVENT   1177
      YEA=YES(81+NUMDIE*2,82+NUMDIE*2,54)                                ADVENT   1178
      NUMDIE=NUMDIE+1                                                    ADVENT   1179
      IF(NUMDIE.EQ.MAXDIE.OR..NOT.YEA)GO TO 20000                        ADVENT   1180
      PLACE(WATER)=0                                                     ADVENT   1181
      PLACE(OIL)=0                                                       ADVENT   1182
      IF(TOTING(LAMP))PROP(LAMP)=0                                       ADVENT   1183
      DO 98 J=1,100                                                      ADVENT   1184
      I=101-J                                                            ADVENT   1185
      IF(.NOT.TOTING(I))GO TO 98                                         ADVENT   1186
      K=OLDLC2                                                           ADVENT   1187
      IF(I.EQ.LAMP)K=1                                                   ADVENT   1188
      CALL DROP(I,K)                                                     ADVENT   1189
98    CONTINUE                                                           ADVENT   1190
      LOC=3                                                              ADVENT   1191
      OLDLOC=LOC                                                         ADVENT   1192
      GO TO 2000                                                         ADVENT   1193
                                                                         ADVENT   1194
C  HE DIED DURING CLOSING TIME.  NO RESURRECTION.  TALLY UP A DEATH AND  ADVENT   1195
                                                                         ADVENT   1196
95    CALL RSPEAK(131)                                                   ADVENT   1197
      NUMDIE=NUMDIE+1                                                    ADVENT   1198
      GO TO 20000                                                        ADVENT   1199
C   ROUTINES FOR PERFORMING THE VARIOUS ACTION VERBS                     ADVENT   1200
                                                                         ADVENT   1201
C  STATEMENT NUMBERS IN THIS SECTION ARE 8000 FOR INTRANSITIVE VERBS, 90 ADVENT   1202
C  TRANSITIVE, PLUS TEN TIMES THE VERB NUMBER.  MANY INTRANSITIVE VERBS  ADVENT   1203
C  TRANSITIVE CODE, AND SOME VERBS USE CODE FOR OTHER VERBS, AS NOTED BE ADVENT   1204
                                                                         ADVENT   1205
C  RANDOM INTRANSITIVE VERBS COME HERE.  CLEAR OBJ JUST IN CASE (SEE "AT ADVENT   1206
                                                                         ADVENT   1207
8000  CALL A5TOA1(WD1,WD1X,5HWHAT?,TK,K)                                 ADVENT   1208
      PRINT 8002,(TK(I),I=1,K)                                           ADVENT   1209
8002  FORMAT(1H ,/1H ,20A1)                                              ADVENT   1210
      OBJ=0                                                              ADVENT   1211
      GO TO 2600                                                         ADVENT   1212
                                                                         ADVENT   1213
C  CARRY, NO OBJECT GIVEN YET.  OK IF ONLY ONE OBJECT PRESENT.           ADVENT   1214
                                                                         ADVENT   1215
8010  IF(ATLOC(LOC).EQ.0.OR.LINK(ATLOC(LOC)).NE.0)GO TO 8000             ADVENT   1216
      DO 8012 I=1,5                                                      ADVENT   1217
      IF(DLOC(I).EQ.LOC.AND.DFLAG.GE.2)GO TO 8000                        ADVENT   1218
8012  CONTINUE                                                           ADVENT   1219
      OBJ=ATLOC(LOC)                                                     ADVENT   1220
                                                                         ADVENT   1221
C  CARRY AN OBJECT.  SPECIAL CASES FOR BIRD AND CAGE (IF BIRD IN CAGE, C ADVENT   1222
C  TAKE ONE WITHOUT THE OTHER.  LIQUIDS ALSO SPECIAL, SINCE THEY DEPEND  ADVENT   1223
C  STATUS OF BOTTLE.  ALSO VARIOUS SIDE EFFECTS, ETC.                    ADVENT   1224
                                                                         ADVENT   1225
9010  IF(TOTING(OBJ))GO TO 2011                                          ADVENT   1226
      SPK=25                                                             ADVENT   1227
      IF(OBJ.EQ.PLANT.AND.PROP(PLANT).LE.0)SPK=115                       ADVENT   1228
      IF(OBJ.EQ.BEAR.AND.PROP(BEAR).EQ.1)SPK=169                         ADVENT   1229
      IF(OBJ.EQ.CHAIN.AND.PROP(BEAR).NE.0)SPK=170                        ADVENT   1230
      IF(FIXED(OBJ).NE.0)GO TO 2011                                      ADVENT   1231
      IF(OBJ.NE.WATER.AND.OBJ.NE.OIL)GO TO 9017                          ADVENT   1232
      IF(HERE(BOTTLE).AND.LIQ(0).EQ.OBJ)GO TO 9018                       ADVENT   1233
      OBJ=BOTTLE                                                         ADVENT   1234
      IF(TOTING(BOTTLE).AND.PROP(BOTTLE).EQ.1)GO TO 9220                 ADVENT   1235
      IF(PROP(BOTTLE).NE.1)SPK=105                                       ADVENT   1236
      IF(.NOT.TOTING(BOTTLE))SPK=104                                     ADVENT   1237
      GO TO 2011                                                         ADVENT   1238
9018  OBJ=BOTTLE                                                         ADVENT   1239
9017  IF(HOLDNG.LT.7)GO TO 9016                                          ADVENT   1240
      CALL RSPEAK(92)                                                    ADVENT   1241
      GO TO 2012                                                         ADVENT   1242
9016  IF(OBJ.NE.BIRD)GO TO 9014                                          ADVENT   1243
      IF(PROP(BIRD).NE.0)GO TO 9014                                      ADVENT   1244
      IF(.NOT.TOTING(ROD))GO TO 9013                                     ADVENT   1245
      CALL RSPEAK(26)                                                    ADVENT   1246
      GO TO 2012                                                         ADVENT   1247
9013  IF(TOTING(CAGE))GO TO 9015                                         ADVENT   1248
      CALL RSPEAK(27)                                                    ADVENT   1249
      GO TO 2012                                                         ADVENT   1250
9015  PROP(BIRD)=1                                                       ADVENT   1251
9014  IF((OBJ.EQ.BIRD.OR.OBJ.EQ.CAGE).AND.PROP(BIRD).NE.0)               ADVENT   1252
     +CALL CARRY(BIRD+CAGE-OBJ,LOC)                                      ADVENT   1253
      CALL CARRY(OBJ,LOC)                                                ADVENT   1254
      K=LIQ(0)                                                           ADVENT   1255
      IF(OBJ.EQ.BOTTLE.AND.K.NE.0)PLACE(K)=-1                            ADVENT   1256
      GO TO 2009                                                         ADVENT   1257
                                                                         ADVENT   1258
C  DISCARD OBJECT.  "THROW" ALSO COMES HERE FOR MOST OBJECTS.  SPECIAL C ADVENT   1259
C  BIRD (MIGHT ATTACK SNAKE OR DRAGON) AND CAGE (MIGHT CONTAIN BIRD) AND ADVENT   1260
C  DROP COINS AT VENDING MACHINE FOR EXTRA BATTERIES.                    ADVENT   1261
                                                                         ADVENT   1262
9020  IF(TOTING(ROD2).AND.OBJ.EQ.ROD.AND..NOT.TOTING(ROD))OBJ=ROD2       ADVENT   1263
      IF(.NOT.TOTING(OBJ))GO TO 2011                                     ADVENT   1264
      IF(OBJ.NE.BIRD.OR..NOT.HERE(SNAKE))GO TO 9024                      ADVENT   1265
      CALL RSPEAK(30)                                                    ADVENT   1266
      IF(CLOSED)GO TO 19000                                              ADVENT   1267
      CALL DSTROY(SNAKE)                                                 ADVENT   1268
C  SET PROP FOR USE BY TRAVEL OPTIONS                                    ADVENT   1269
      PROP(SNAKE)=1                                                      ADVENT   1270
9021  K=LIQ(0)                                                           ADVENT   1271
      IF(K.EQ.OBJ)OBJ=BOTTLE                                             ADVENT   1272
      IF(OBJ.EQ.BOTTLE.AND.K.NE.0)PLACE(K)=0                             ADVENT   1273
      IF(OBJ.EQ.CAGE.AND.PROP(BIRD).NE.0)CALL DROP(BIRD,LOC)             ADVENT   1274
      IF(OBJ.EQ.BIRD)PROP(BIRD)=0                                        ADVENT   1275
      CALL DROP(OBJ,LOC)                                                 ADVENT   1276
      GO TO 2012                                                         ADVENT   1277
                                                                         ADVENT   1278
9024  IF(OBJ.NE.COINS.OR..NOT.HERE(VEND))GO TO 9025                      ADVENT   1279
      CALL DSTROY(COINS)                                                 ADVENT   1280
      CALL DROP(BATTER,LOC)                                              ADVENT   1281
      CALL PSPEAK(BATTER,0)                                              ADVENT   1282
      GO TO 2012                                                         ADVENT   1283
                                                                         ADVENT   1284
9025  IF(OBJ.NE.BIRD.OR..NOT.AT(DRAGON).OR.PROP(DRAGON)                  ADVENT   1285
     +.NE.0) GOTO 9026                                                   ADVENT   1286
      CALL RSPEAK(154)                                                   ADVENT   1287
      CALL DSTROY(BIRD)                                                  ADVENT   1288
      PROP(BIRD)=0                                                       ADVENT   1289
      IF(PLACE(SNAKE).EQ.PLAC(SNAKE))TALLY2=TALLY2+1                     ADVENT   1290
      GO TO 2012                                                         ADVENT   1291
                                                                         ADVENT   1292
9026  IF(OBJ.NE.BEAR.OR..NOT.AT(TROLL))GO TO 9027                        ADVENT   1293
      CALL RSPEAK(163)                                                   ADVENT   1294
      CALL MOVE(TROLL,0)                                                 ADVENT   1295
      CALL MOVE(TROLL+100,0)                                             ADVENT   1296
      CALL MOVE(TROLL2,PLAC(TROLL))                                      ADVENT   1297
      CALL MOVE(TROLL2+100,FIXD(TROLL))                                  ADVENT   1298
      CALL JUGGLE(CHASM)                                                 ADVENT   1299
      PROP(TROLL)=2                                                      ADVENT   1300
      GO TO 9021                                                         ADVENT   1301
                                                                         ADVENT   1302
9027  IF(OBJ.EQ.VASE.AND.LOC.NE.PLAC(PILLOW))GO TO 9028                  ADVENT   1303
      CALL RSPEAK(54)                                                    ADVENT   1304
      GO TO 9021                                                         ADVENT   1305
                                                                         ADVENT   1306
9028  PROP(VASE)=2                                                       ADVENT   1307
      IF(AT(PILLOW))PROP(VASE)=0                                         ADVENT   1308
      CALL PSPEAK(VASE,PROP(VASE)+1)                                     ADVENT   1309
      IF(PROP(VASE).NE.0)FIXED(VASE)=-1                                  ADVENT   1310
      GO TO 9021                                                         ADVENT   1311
                                                                         ADVENT   1312
C  SAY.  ECHO WD2 (OR WD1 IF NO WD2 (SAY WHAT?, ETC.).)  MAGIC WORDS OVE ADVENT   1313
                                                                         ADVENT   1314
9030  CALL A5TOA1(WD2,WD2X,2H".,TK,K)                                    ADVENT   1315
      IF(WD2.EQ.0)CALL A5TOA1(WD1,WD1X,2H".,TK,K)                        ADVENT   1316
      IF(WD2.NE.0)WD1=WD2                                                ADVENT   1317
      I=VOCAB(WD1,-1)                                                    ADVENT   1318
      IF(I.EQ.62.OR.I.EQ.65.OR.I.EQ.71.OR.I.EQ.2025)GO TO 9035           ADVENT   1319
      PRINT 9032,(TK(I),I=1,K)                                           ADVENT   1320
9032  FORMAT(1H ,/* OKAY, "*,20A1)                                       ADVENT   1321
      GO TO 2012                                                         ADVENT   1322
                                                                         ADVENT   1323
9035  WD2=0                                                              ADVENT   1324
      OBJ=0                                                              ADVENT   1325
      GO TO 2630                                                         ADVENT   1326
                                                                         ADVENT   1327
C  LOCK, UNLOCK, NO OBJECT GIVEN.  ASSUME VARIOUS THINGS IF PRESENT.     ADVENT   1328
                                                                         ADVENT   1329
8040  SPK=28                                                             ADVENT   1330
      IF(HERE(CLAM))OBJ=CLAM                                             ADVENT   1331
      IF(HERE(OYSTER))OBJ=OYSTER                                         ADVENT   1332
      IF(AT(DOOR))OBJ=DOOR                                               ADVENT   1333
      IF(AT(GRATE))OBJ=GRATE                                             ADVENT   1334
      IF(OBJ.NE.0.AND.HERE(CHAIN))GO TO 8000                             ADVENT   1335
      IF(HERE(CHAIN))OBJ=CHAIN                                           ADVENT   1336
      IF(OBJ.EQ.0)GO TO 2011                                             ADVENT   1337
                                                                         ADVENT   1338
C  LOCK, UNLOCK OBJECT.  SPECIAL STUFF FOR OPENING CLAM/OYSTER AND FOR C ADVENT   1339
                                                                         ADVENT   1340
9040  IF(OBJ.EQ.CLAM.OR.OBJ.EQ.OYSTER)GO TO 9046                         ADVENT   1341
      IF(OBJ.EQ.DOOR)SPK=111                                             ADVENT   1342
      IF(OBJ.EQ.DOOR.AND.PROP(DOOR).EQ.1)SPK=54                          ADVENT   1343
      IF(OBJ.EQ.CAGE)SPK=32                                              ADVENT   1344
      IF(OBJ.EQ.KEYS)SPK=55                                              ADVENT   1345
      IF(OBJ.EQ.GRATE.OR.OBJ.EQ.CHAIN)SPK=31                             ADVENT   1346
      IF(SPK.NE.31.OR..NOT.HERE(KEYS))GO TO 2011                         ADVENT   1347
      IF(OBJ.EQ.CHAIN)GO TO 9048                                         ADVENT   1348
      IF(.NOT.CLOSNG)GO TO 9043                                          ADVENT   1349
      K=130                                                              ADVENT   1350
      IF(.NOT.PANIC)CLOCK2=15                                            ADVENT   1351
      PANIC=.TRUE.                                                       ADVENT   1352
      GO TO 2010                                                         ADVENT   1353
                                                                         ADVENT   1354
9043  K=34+PROP(GRATE)                                                   ADVENT   1355
      PROP(GRATE)=1                                                      ADVENT   1356
      IF(VERB.EQ.LOCK)PROP(GRATE)=0                                      ADVENT   1357
      K=K+2*PROP(GRATE)                                                  ADVENT   1358
      GO TO 2010                                                         ADVENT   1359
                                                                         ADVENT   1360
C  CLAM/OYSTER.                                                          ADVENT   1361
9046  K=0                                                                ADVENT   1362
      IF(OBJ.EQ.OYSTER)K=1                                               ADVENT   1363
      SPK=124+K                                                          ADVENT   1364
      IF(TOTING(OBJ))SPK=120+K                                           ADVENT   1365
      IF(.NOT.TOTING(TRIDNT))SPK=122+K                                   ADVENT   1366
      IF(VERB.EQ.LOCK)SPK=61                                             ADVENT   1367
      IF(SPK.NE.124)GO TO 2011                                           ADVENT   1368
      CALL DSTROY(CLAM)                                                  ADVENT   1369
      CALL DROP(OYSTER,LOC)                                              ADVENT   1370
      CALL DROP(PEARL,105)                                               ADVENT   1371
      GO TO 2011                                                         ADVENT   1372
                                                                         ADVENT   1373
C  CHAIN.                                                                ADVENT   1374
9048  IF(VERB.EQ.LOCK)GO TO 9049                                         ADVENT   1375
      SPK=171                                                            ADVENT   1376
      IF(PROP(BEAR).EQ.0)SPK=41                                          ADVENT   1377
      IF(PROP(CHAIN).EQ.0)SPK=37                                         ADVENT   1378
      IF(SPK.NE.171)GO TO 2011                                           ADVENT   1379
      PROP(CHAIN)=0                                                      ADVENT   1380
      FIXED(CHAIN)=0                                                     ADVENT   1381
      IF(PROP(BEAR).NE.3)PROP(BEAR)=2                                    ADVENT   1382
      FIXED(BEAR)=2-PROP(BEAR)                                           ADVENT   1383
      GO TO 2011                                                         ADVENT   1384
                                                                         ADVENT   1385
9049  SPK=172                                                            ADVENT   1386
      IF(PROP(CHAIN).NE.0)SPK=34                                         ADVENT   1387
      IF(LOC.NE.PLAC(CHAIN))SPK=173                                      ADVENT   1388
      IF(SPK.NE.172)GO TO 2011                                           ADVENT   1389
      PROP(CHAIN)=2                                                      ADVENT   1390
      IF(TOTING(CHAIN))CALL DROP(CHAIN,LOC)                              ADVENT   1391
      FIXED(CHAIN)=-1                                                    ADVENT   1392
      GO TO 2011                                                         ADVENT   1393
                                                                         ADVENT   1394
C  LIGHT LAMP                                                            ADVENT   1395
                                                                         ADVENT   1396
9070  IF(.NOT.HERE(LAMP))GO TO 2011                                      ADVENT   1397
      SPK=184                                                            ADVENT   1398
      IF(LIMIT.LT.0)GO TO 2011                                           ADVENT   1399
      PROP(LAMP)=1                                                       ADVENT   1400
      CALL RSPEAK(39)                                                    ADVENT   1401
      IF(WZDARK)GO TO 2000                                               ADVENT   1402
      GO TO 2012                                                         ADVENT   1403
                                                                         ADVENT   1404
C  LAMP OFF                                                              ADVENT   1405
                                                                         ADVENT   1406
9080  IF(.NOT.HERE(LAMP))GO TO 2011                                      ADVENT   1407
      PROP(LAMP)=0                                                       ADVENT   1408
      CALL RSPEAK(40)                                                    ADVENT   1409
      IF(DARK(0))CALL RSPEAK(16)                                         ADVENT   1410
      GO TO 2012                                                         ADVENT   1411
                                                                         ADVENT   1412
C  WAVE.  NO EFFECT UNLESS WAVING ROD AT FISSURE.                        ADVENT   1413
                                                                         ADVENT   1414
9090  IF((.NOT.TOTING(OBJ)).AND.(OBJ.NE.ROD.OR..NOT.TOTING(ROD2)))       ADVENT   1415
     +SPK=29                                                             ADVENT   1416
      IF(OBJ.NE.ROD.OR..NOT.AT(FISSUR).OR..NOT.TOTING(OBJ)               ADVENT   1417
     +.OR.CLOSNG)GO TO 2011                                              ADVENT   1418
      PROP(FISSUR)=1-PROP(FISSUR)                                        ADVENT   1419
      CALL PSPEAK(FISSUR,2-PROP(FISSUR))                                 ADVENT   1420
      GO TO 2012                                                         ADVENT   1421
                                                                         ADVENT   1422
C  ATTACK.  ASSUME TARGET IF UNAMBIGUOUS.  "THROW" ALSO LINKS HERE.  ATT ADVENT   1423
C  OBJECTS FALL INTO TWO CATEGORIES: ENEMIES (SNAKE, DWARF, ETC.)  AND O ADVENT   1424
C  (BIRD, CLAM).  AMBIGUOUS IF TWO ENEMIES, OR IF NO ENEMIES BUT TWO OTH ADVENT   1425
                                                                         ADVENT   1426
9120  DO 9121 I=1,5                                                      ADVENT   1427
      IF(DLOC(I).EQ.LOC.AND.DFLAG.GE.2)GO TO 9122                        ADVENT   1428
9121  CONTINUE                                                           ADVENT   1429
      I=0                                                                ADVENT   1430
9122  IF(OBJ.NE.0)GO TO 9124                                             ADVENT   1431
      IF(I.NE.0)OBJ=DWARF                                                ADVENT   1432
      IF(HERE(SNAKE))OBJ=OBJ*100+SNAKE                                   ADVENT   1433
      IF(AT(DRAGON).AND.PROP(DRAGON).EQ.0)OBJ=OBJ*100+DRAGON             ADVENT   1434
      IF(AT(TROLL))OBJ=OBJ*100+TROLL                                     ADVENT   1435
      IF(HERE(BEAR).AND.PROP(BEAR).EQ.0)OBJ=OBJ*100+BEAR                 ADVENT   1436
      IF(OBJ.GT.100)GO TO 8000                                           ADVENT   1437
      IF(OBJ.NE.0)GO TO 9124                                             ADVENT   1438
C  CAN*T ATTACK BIRD BY THROWING AXE.                                    ADVENT   1439
      IF(HERE(BIRD).AND.VERB.NE.THROW)OBJ=BIRD                           ADVENT   1440
C  CLAM AND OYSTER BOTH TREATED AS CLAM FOR INTRANSITIVE CASE; NO HARM D ADVENT   1441
      IF(HERE(CLAM).OR.HERE(OYSTER))OBJ=100*OBJ+CLAM                     ADVENT   1442
      IF(OBJ.GT.100)GO TO 8000                                           ADVENT   1443
9124  IF(OBJ.NE.BIRD)GO TO 9125                                          ADVENT   1444
      SPK=137                                                            ADVENT   1445
      IF(CLOSED)GO TO 2011                                               ADVENT   1446
      CALL DSTROY(BIRD)                                                  ADVENT   1447
      PROP(BIRD)=0                                                       ADVENT   1448
      IF(PLACE(SNAKE).EQ.PLAC(SNAKE))TALLY2=TALLY2+1                     ADVENT   1449
      SPK=45                                                             ADVENT   1450
9125  IF(OBJ.EQ.0)SPK=44                                                 ADVENT   1451
      IF(OBJ.EQ.CLAM.OR.OBJ.EQ.OYSTER)SPK=150                            ADVENT   1452
      IF(OBJ.EQ.SNAKE)SPK=46                                             ADVENT   1453
      IF(OBJ.EQ.DWARF)SPK=49                                             ADVENT   1454
      IF(OBJ.EQ.DWARF.AND.CLOSED)GO TO 19000                             ADVENT   1455
      IF(OBJ.EQ.DRAGON)SPK=167                                           ADVENT   1456
      IF(OBJ.EQ.TROLL)SPK=157                                            ADVENT   1457
      IF(OBJ.EQ.BEAR)SPK=165+(PROP(BEAR)+1)/2                            ADVENT   1458
      IF(OBJ.NE.DRAGON.OR.PROP(DRAGON).NE.0)GO TO 2011                   ADVENT   1459
C  FUN STUFF FOR DRAGON.  IF HE INSISTS ON ATTACKING IT, WIN!  SET PROP
C  MOVE DRAGON TO CENTRAL LOC (STILL FIXED), MOVE RUG THERE (NOT FIXED), ADVENT   1461
C  MOVE HIM THERE, TOO.  THEN DO A NULL MOTION TO GET NEW DESCRIPTION.   ADVENT   1462
      CALL RSPEAK(49)                                                    ADVENT   1463
      VERB=0                                                             ADVENT   1464
      OBJ=0                                                              ADVENT   1465
      CALL GETIN(WD1,WD1X,WD2,WD2X)                                      ADVENT   1466
      IF(WD1.NE.1HY.AND.WD1.NE.3HYES)GO TO 2608                          ADVENT   1467
      CALL PSPEAK(DRAGON,1)                                              ADVENT   1468
      PROP(DRAGON)=2                                                     ADVENT   1469
      PROP(RUG)=0                                                        ADVENT   1470
      K=(PLAC(DRAGON)+FIXD(DRAGON))/2                                    ADVENT   1471
      CALL MOVE(DRAGON+100,-1)                                           ADVENT   1472
      CALL MOVE(RUG+100,0)                                               ADVENT   1473
      CALL MOVE(DRAGON,K)                                                ADVENT   1474
      CALL MOVE(RUG,K)                                                   ADVENT   1475
      DO 9126 OBJ=1,100                                                  ADVENT   1476
      IF(PLACE(OBJ).EQ.PLAC(DRAGON).OR.PLACE(OBJ).EQ.FIXD(DRAGON))       ADVENT   1477
     +CALL MOVE(OBJ,K)                                                   ADVENT   1478
9126  CONTINUE                                                           ADVENT   1479
      LOC=K                                                              ADVENT   1480
      K=NULL                                                             ADVENT   1481
      GO TO 8                                                            ADVENT   1482
                                                                         ADVENT   1483
C  POUR.  IF NO OBJECT, OR OBJECT IS BOTTLE, ASSUME CONTENTS OF BOTTLE.  ADVENT   1484
C  SPECIAL TESTS FOR POURING WATER OR OIL ON PLANT OR RUSTY DOOR.        ADVENT   1485
                                                                         ADVENT   1486
9130  IF(OBJ.EQ.BOTTLE.OR.OBJ.EQ.0)OBJ=LIQ(0)                            ADVENT   1487
      IF(OBJ.EQ.0)GO TO 8000                                             ADVENT   1488
      IF(.NOT.TOTING(OBJ))GO TO 2011                                     ADVENT   1489
      SPK=78                                                             ADVENT   1490
      IF(OBJ.NE.OIL.AND.OBJ.NE.WATER)GO TO 2011                          ADVENT   1491
      PROP(BOTTLE)=1                                                     ADVENT   1492
      PLACE(OBJ)=0                                                       ADVENT   1493
      SPK=77                                                             ADVENT   1494
      IF(.NOT.(AT(PLANT).OR.AT(DOOR)))GO TO 2011                         ADVENT   1495
                                                                         ADVENT   1496
      IF(AT(DOOR))GO TO 9132                                             ADVENT   1497
      SPK=112                                                            ADVENT   1498
      IF(OBJ.NE.WATER)GO TO 2011                                         ADVENT   1499
      CALL PSPEAK(PLANT,PROP(PLANT)+1)                                   ADVENT   1500
      PROP(PLANT)=MOD(PROP(PLANT)+2,6)                                   ADVENT   1501
      PROP(PLANT2)=PROP(PLANT)/2                                         ADVENT   1502
      K=NULL                                                             ADVENT   1503
      GO TO 8                                                            ADVENT   1504
                                                                         ADVENT   1505
9132  PROP(DOOR)=0                                                       ADVENT   1506
      IF(OBJ.EQ.OIL)PROP(DOOR)=1                                         ADVENT   1507
      SPK=113+PROP(DOOR)                                                 ADVENT   1508
      GO TO 2011                                                         ADVENT   1509
                                                                         ADVENT   1510
C  EAT.  INTRANSITIVE: ASSUME FOOD IF PRESENT, ELSE ASK WHAT.  TRANSITIV ADVENT   1511
C  OK, SOME THINGS LOSE APPETITE, REST ARE RIDICULOUS.                   ADVENT   1512
                                                                         ADVENT   1513
8140  IF(.NOT.HERE(FOOD))GO TO 8000                                      ADVENT   1514
8142  CALL DSTROY(FOOD)                                                  ADVENT   1515
      SPK=72                                                             ADVENT   1516
      GO TO 2011                                                         ADVENT   1517
                                                                         ADVENT   1518
9140  IF(OBJ.EQ.FOOD)GO TO 8142                                          ADVENT   1519
      IF(OBJ.EQ.BIRD.OR.OBJ.EQ.SNAKE.OR.OBJ.EQ.CLAM.OR.OBJ.EQ.OYSTER     ADVENT   1520
     +.OR.OBJ.EQ.DWARF.OR.OBJ.EQ.DRAGON.OR.OBJ.EQ.TROLL                  ADVENT   1521
     +.OR.OBJ.EQ.BEAR)SPK=71                                             ADVENT   1522
      GO TO 2011                                                         ADVENT   1523
                                                                         ADVENT   1524
C  DRINK.  IF NO OBJECT, ASSUME WATER AND LOOK FOR IT HERE.  IF WATER IS ADVENT   1525
C  THE BOTTLE, DRINK THAT, ELSE MUST BE AT A WATER LOC, SO DRINK STREAM. ADVENT   1526
                                                                         ADVENT   1527
9150  IF(OBJ.EQ.0.AND.LIQLOC(LOC).NE.WATER.AND.(LIQ(0).NE.WATER          ADVENT   1528
     +.OR..NOT.HERE(BOTTLE)))GO TO 8000                                  ADVENT   1529
      IF(OBJ.NE.0.AND.OBJ.NE.WATER)SPK=110                               ADVENT   1530
      IF(SPK.EQ.110.OR.LIQ(0).NE.WATER.OR..NOT.HERE(BOTTLE))GO TO 2011   ADVENT   1531
      PROP(BOTTLE)=1                                                     ADVENT   1532
      PLACE(WATER)=0                                                     ADVENT   1533
      SPK=74                                                             ADVENT   1534
      GO TO 2011                                                         ADVENT   1535
                                                                         ADVENT   1536
C  RUB.  YIELDS VARIOUS SNIDE REMARKS.                                   ADVENT   1537
                                                                         ADVENT   1538
9160  IF(OBJ.NE.LAMP)SPK=76                                              ADVENT   1539
      GO TO 2011                                                         ADVENT   1540
                                                                         ADVENT   1541
C  THROW.  SAME AS DISCARD UNLESS AXE.  THEN SAME AS ATTACK EXCEPT IGNOR ADVENT   1542
C  AND IF DWARF IS PRESENT THEN ONE MIGHT BE KILLED.  (ONLY WAY TO DO SO ADVENT   1543
C  AXE ALSO SPECIAL FOR DRAGON, BEAR, AND TROLL.  TREASURES SPECIAL FOR  ADVENT   1544
                                                                         ADVENT   1545
9170  IF(TOTING(ROD2).AND.OBJ.EQ.ROD.AND..NOT.TOTING(ROD))OBJ=ROD2       ADVENT   1546
      IF(.NOT.TOTING(OBJ))GO TO 2011                                     ADVENT   1547
      IF(OBJ.GE.50.AND.OBJ.LE.MAXTRS.AND.AT(TROLL))GO TO 9178            ADVENT   1548
      IF(OBJ.EQ.FOOD.AND.HERE(BEAR))GO TO 9177                           ADVENT   1549
      IF(OBJ.NE.AXE)GO TO 9020                                           ADVENT   1550
      DO 9171 I=1,5                                                      ADVENT   1551
C  NEEDN*T CHECK DFLAG IF AXE IS HERE.                                   ADVENT   1552
      IF(DLOC(I).EQ.LOC)GO TO 9172                                       ADVENT   1553
9171  CONTINUE                                                           ADVENT   1554
      SPK=152                                                            ADVENT   1555
      IF(AT(DRAGON).AND.PROP(DRAGON).EQ.0)GO TO 9175                     ADVENT   1556
      SPK=158                                                            ADVENT   1557
      IF(AT(TROLL))GO TO 9175                                            ADVENT   1558
      IF(HERE(BEAR).AND.PROP(BEAR).EQ.0)GO TO 9176                       ADVENT   1559
      OBJ=0                                                              ADVENT   1560
      GO TO 9120                                                         ADVENT   1561
                                                                         ADVENT   1562
9172  SPK=48                                                             ADVENT   1563
C  IF SAVED NOT = -1, HE BYPASSED THE "START" CALL.                      ADVENT   1564
      IF(RAN(3).EQ.0.OR.SAVED.NE.-1)GO TO 9175                           ADVENT   1565
      DSEEN(I)=.FALSE.                                                   ADVENT   1566
      DLOC(I)=0                                                          ADVENT   1567
      SPK=47                                                             ADVENT   1568
      DKILL=DKILL+1                                                      ADVENT   1569
      IF(DKILL.EQ.1)SPK=149                                              ADVENT   1570
9175  CALL RSPEAK(SPK)                                                   ADVENT   1571
      CALL DROP(AXE,LOC)                                                 ADVENT   1572
      K=NULL                                                             ADVENT   1573
      GO TO 8                                                            ADVENT   1574
                                                                         ADVENT   1575
C  THIS*LL TEACH HIM TO THROW THE AXE AT THE BEAR!
9176  SPK=164                                                            ADVENT   1577
      CALL DROP(AXE,LOC)                                                 ADVENT   1578
      FIXED(AXE)=-1                                                      ADVENT   1579
      PROP(AXE)=1                                                        ADVENT   1580
      CALL JUGGLE(BEAR)                                                  ADVENT   1581
      GO TO 2011                                                         ADVENT   1582
                                                                         ADVENT   1583
C  BUT THROWING FOOD IS ANOTHER STORY.                                   ADVENT   1584
9177  OBJ=BEAR                                                           ADVENT   1585
      GO TO 9210                                                         ADVENT   1586
                                                                         ADVENT   1587
9178  SPK=159                                                            ADVENT   1588
C  SNARF A TREASURE FOR THE TROLL.                                       ADVENT   1589
      CALL DROP(OBJ,0)                                                   ADVENT   1590
      CALL MOVE(TROLL,0)                                                 ADVENT   1591
      CALL MOVE(TROLL+100,0)                                             ADVENT   1592
      CALL DROP(TROLL2,PLAC(TROLL))                                      ADVENT   1593
      CALL DROP(TROLL2+100,FIXD(TROLL))                                  ADVENT   1594
      CALL JUGGLE(CHASM)                                                 ADVENT   1595
      GO TO 2011                                                         ADVENT   1596
                                                                         ADVENT   1597
C  QUIT.  INTRANSITIVE ONLY.  VERIFY INTENT AND EXIT IF THAT*S WHAT HE W ADVENT   1598
                                                                         ADVENT   1599
8180  GAVEUP=YES(22,54,54)                                               ADVENT   1600
8185  IF(GAVEUP)GO TO 20000                                              ADVENT   1601
      GO TO 2012                                                         ADVENT   1602
                                                                         ADVENT   1603
C  FIND.  MIGHT BE CARRYING IT, OR IT MIGHT BE HERE.  ELSE GIVE CAVEAT.  ADVENT   1604
                                                                         ADVENT   1605
9190  IF(AT(OBJ).OR.(LIQ(0).EQ.OBJ.AND.AT(BOTTLE))                       ADVENT   1606
     +.OR.K.EQ.LIQLOC(LOC))SPK=94                                        ADVENT   1607
      DO 9192 I=1,5                                                      ADVENT   1608
9192  IF(DLOC(I).EQ.LOC.AND.DFLAG.GE.2.AND.OBJ.EQ.DWARF)SPK=94           ADVENT   1609
      IF(CLOSED)SPK=138                                                  ADVENT   1610
      IF(TOTING(OBJ))SPK=24                                              ADVENT   1611
      GO TO 2011                                                         ADVENT   1612
                                                                         ADVENT   1613
C  INVENTORY.  IF OBJECT, TREAT SAME AS FIND.  ELSE REPORT ON CURRENT BU ADVENT   1614
                                                                         ADVENT   1615
8200  SPK=98                                                             ADVENT   1616
      DO 8201 I=1,100                                                    ADVENT   1617
      IF(I.EQ.BEAR.OR..NOT.TOTING(I))GO TO 8201                          ADVENT   1618
      IF(SPK.EQ.98)CALL RSPEAK(99)                                       ADVENT   1619
      BLKLIN=.FALSE.                                                     ADVENT   1620
      CALL PSPEAK(I,-1)                                                  ADVENT   1621
      BLKLIN=.TRUE.                                                      ADVENT   1622
      SPK=0                                                              ADVENT   1623
8201  CONTINUE                                                           ADVENT   1624
      IF(TOTING(BEAR))SPK=141                                            ADVENT   1625
      GO TO 2011                                                         ADVENT   1626
                                                                         ADVENT   1627
C  FEED.  IF BIRD, NO SEED.  SNAKE, DRAGON, TROLL: QUIP.  IF DWARF, MAKE ADVENT   1628
C  MAD.  BEAR, SPECIAL.                                                  ADVENT   1629
                                                                         ADVENT   1630
9210  IF(OBJ.NE.BIRD)GO TO 9212                                          ADVENT   1631
      SPK=100                                                            ADVENT   1632
      GO TO 2011                                                         ADVENT   1633
                                                                         ADVENT   1634
9212  IF(OBJ.NE.SNAKE.AND.OBJ.NE.DRAGON.AND.OBJ.NE.TROLL)GO TO 9213      ADVENT   1635
      SPK=102                                                            ADVENT   1636
      IF(OBJ.EQ.DRAGON.AND.PROP(DRAGON).NE.0)SPK=110                     ADVENT   1637
      IF(OBJ.EQ.TROLL)SPK=182                                            ADVENT   1638
      IF(OBJ.NE.SNAKE.OR.CLOSED.OR..NOT.HERE(BIRD))GO TO 2011            ADVENT   1639
      SPK=101                                                            ADVENT   1640
      CALL DSTROY(BIRD)                                                  ADVENT   1641
      PROP(BIRD)=0                                                       ADVENT   1642
      TALLY2=TALLY2+1                                                    ADVENT   1643
      GO TO 2011                                                         ADVENT   1644
                                                                         ADVENT   1645
9213  IF(OBJ.NE.DWARF)GO TO 9214                                         ADVENT   1646
      IF(.NOT.HERE(FOOD))GO TO 2011                                      ADVENT   1647
      SPK=103                                                            ADVENT   1648
      DFLAG=DFLAG+1                                                      ADVENT   1649
      GO TO 2011                                                         ADVENT   1650
                                                                         ADVENT   1651
9214  IF(OBJ.NE.BEAR)GO TO 9215                                          ADVENT   1652
      IF(PROP(BEAR).EQ.0)SPK=102                                         ADVENT   1653
      IF(PROP(BEAR).EQ.3)SPK=110                                         ADVENT   1654
      IF(.NOT.HERE(FOOD))GO TO 2011                                      ADVENT   1655
      CALL DSTROY(FOOD)                                                  ADVENT   1656
      PROP(BEAR)=1                                                       ADVENT   1657
      FIXED(AXE)=0                                                       ADVENT   1658
      PROP(AXE)=0                                                        ADVENT   1659
      SPK=168                                                            ADVENT   1660
      GO TO 2011                                                         ADVENT   1661
                                                                         ADVENT   1662
9215  SPK=14                                                             ADVENT   1663
      GO TO 2011                                                         ADVENT   1664
                                                                         ADVENT   1665
C  FILL.  BOTTLE MUST BE EMPTY, AND SOME LIQUID AVAILABLE.  (VASE IS NAS ADVENT   1666
                                                                         ADVENT   1667
9220  IF(OBJ.EQ.VASE)GO TO 9222                                          ADVENT   1668
      IF(OBJ.NE.0.AND.OBJ.NE.BOTTLE)GO TO 2011                           ADVENT   1669
      IF(OBJ.EQ.0.AND..NOT.HERE(BOTTLE))GO TO 8000                       ADVENT   1670
      SPK=107                                                            ADVENT   1671
      IF(LIQLOC(LOC).EQ.0)SPK=106                                        ADVENT   1672
      IF(LIQ(0).NE.0)SPK=105                                             ADVENT   1673
      IF(SPK.NE.107)GO TO 2011                                           ADVENT   1674
      PROP(BOTTLE)=MOD(COND(LOC),4)/2*2                                  ADVENT   1675
      K=LIQ(0)                                                           ADVENT   1676
      IF(TOTING(BOTTLE))PLACE(K)=-1                                      ADVENT   1677
      IF(K.EQ.OIL)SPK=108                                                ADVENT   1678
      GO TO 2011                                                         ADVENT   1679
                                                                         ADVENT   1680
9222  SPK=29                                                             ADVENT   1681
      IF(LIQLOC(LOC).EQ.0)SPK=144                                        ADVENT   1682
      IF(LIQLOC(LOC).EQ.0.OR..NOT.TOTING(VASE))GO TO 2011                ADVENT   1683
      CALL RSPEAK(145)                                                   ADVENT   1684
      PROP(VASE)=2                                                       ADVENT   1685
      FIXED(VASE)=-1                                                     ADVENT   1686
      GO TO 9024                                                         ADVENT   1687
                                                                         ADVENT   1688
C  BLAST.  NO EFFECT UNLESS YOU*VE GOT DYNAMITE, WHICH IS A NEAT TRICK!
                                                                         ADVENT   1690
9230  IF(PROP(ROD2).LT.0.OR..NOT.CLOSED)GO TO 2011                       ADVENT   1691
      BONUS=133                                                          ADVENT   1692
      IF(LOC.EQ.115)BONUS=134                                            ADVENT   1693
      IF(HERE(ROD2))BONUS=135                                            ADVENT   1694
      CALL RSPEAK(BONUS)                                                 ADVENT   1695
      GO TO 20000                                                        ADVENT   1696
                                                                         ADVENT   1697
C  SCORE.   GO TO  SCORING SECTION, WHICH WILL RETURN TO 8241 IF SCORNG  ADVENT   1698
                                                                         ADVENT   1699
8240  SCORNG=.TRUE.                                                      ADVENT   1700
      GO TO 20000                                                        ADVENT   1701
                                                                         ADVENT   1702
8241  SCORNG=.FALSE.                                                     ADVENT   1703
      PRINT 8243,SCORE,MXSCOR                                            ADVENT   1704
8243  FORMAT(1H ,/* IF YOU WERE TO QUIT NOW, YOU WOULD SCORE*,I4         ADVENT   1705
     +,* OUT OF A POSSIBLE*,I4,*.*)                                      ADVENT   1706
      GAVEUP=YES(143,54,54)                                              ADVENT   1707
      GO TO 8185                                                         ADVENT   1708
                                                                         ADVENT   1709
C  FEE FIE FOE FOO (AND FUM).  ADVANCE TO NEXT STATE IF GIVEN IN PROPER  ADVENT   1710
C  LOOK UP WD1 IN SECTION 3 OF VOCAB TO DETERMINE WHICH WORD WE*VE GOT.  ADVENT   1711
C  WORD ZIPS THE EGGS BACK TO THE GIANT ROOM (UNLESS ALREADY THERE).     ADVENT   1712
                                                                         ADVENT   1713
8250  K=VOCAB(WD1,3)                                                     ADVENT   1714
      SPK=42                                                             ADVENT   1715
      IF(FOOBAR.EQ.1-K)GO TO 8252                                        ADVENT   1716
      IF(FOOBAR.NE.0)SPK=151                                             ADVENT   1717
      GO TO 2011                                                         ADVENT   1718
                                                                         ADVENT   1719
8252  FOOBAR=K                                                           ADVENT   1720
      IF(K.NE.4)GO TO 2009                                               ADVENT   1721
      FOOBAR=0                                                           ADVENT   1722
      IF(PLACE(EGGS).EQ.PLAC(EGGS)                                       ADVENT   1723
     +.OR.(TOTING(EGGS).AND.LOC.EQ.PLAC(EGGS)))GO TO 2011                ADVENT   1724
C  BRING BACK TROLL IF WE STEAL THE EGGS BACK FROM HIM BEFORE CROSSING.  ADVENT   1725
      IF(PLACE(EGGS).EQ.0.AND.PLACE(TROLL).EQ.0.AND.PROP(TROLL).EQ.0)    ADVENT   1726
     +PROP(TROLL)=1                                                      ADVENT   1727
      K=2                                                                ADVENT   1728
      IF(HERE(EGGS))K=1                                                  ADVENT   1729
      IF(LOC.EQ.PLAC(EGGS))K=0                                           ADVENT   1730
      CALL MOVE(EGGS,PLAC(EGGS))                                         ADVENT   1731
      CALL PSPEAK(EGGS,K)                                                ADVENT   1732
      GO TO 2012                                                         ADVENT   1733
                                                                         ADVENT   1734
C  BRIEF.  INTRANSITIVE ONLY.  SUPPRESS LONG DESCRIPTIONS AFTER FIRST TI ADVENT   1735
                                                                         ADVENT   1736
8260  SPK=156                                                            ADVENT   1737
      ABBNUM=10000                                                       ADVENT   1738
      DETAIL=3                                                           ADVENT   1739
      GO TO 2011                                                         ADVENT   1740
                                                                         ADVENT   1741
C  READ.  MAGAZINES IN DWARVISH, MESSAGE WE*VE SEEN, AND . . . OYSTER?   ADVENT   1742
                                                                         ADVENT   1743
8270  IF(HERE(MAGZIN))OBJ=MAGZIN                                         ADVENT   1744
      IF(HERE(TABLET))OBJ=OBJ*100+TABLET                                 ADVENT   1745
      IF(HERE(MESSAG))OBJ=OBJ*100+MESSAG                                 ADVENT   1746
      IF(CLOSED.AND.TOTING(OYSTER))OBJ=OYSTER                            ADVENT   1747
      IF(OBJ.GT.100.OR.OBJ.EQ.0.OR.DARK(0))GO TO 8000                    ADVENT   1748
                                                                         ADVENT   1749
9270  IF(DARK(0))GO TO 5190                                              ADVENT   1750
      IF(OBJ.EQ.MAGZIN)SPK=190                                           ADVENT   1751
      IF(OBJ.EQ.TABLET)SPK=196                                           ADVENT   1752
      IF(OBJ.EQ.MESSAG)SPK=191                                           ADVENT   1753
      IF(OBJ.EQ.OYSTER.AND.HINTED(2).AND.TOTING(OYSTER))SPK=194          ADVENT   1754
      IF(OBJ.NE.OYSTER.OR.HINTED(2).OR..NOT.TOTING(OYSTER)               ADVENT   1755
     +.OR..NOT.CLOSED)GO TO 2011                                         ADVENT   1756
      HINTED(2)=YES(192,193,54)                                          ADVENT   1757
      GO TO 2012                                                         ADVENT   1758
                                                                         ADVENT   1759
C  BREAK.  ONLY WORKS FOR MIRROR IN REPOSITORY AND, OF COURSE, THE VASE. ADVENT   1760
                                                                         ADVENT   1761
9280  IF(OBJ.EQ.MIRROR)SPK=148                                           ADVENT   1762
      IF(OBJ.EQ.VASE.AND.PROP(VASE).EQ.0)GO TO 9282                      ADVENT   1763
      IF(OBJ.NE.MIRROR.OR..NOT.CLOSED)GO TO 2011                         ADVENT   1764
      CALL RSPEAK(197)                                                   ADVENT   1765
      GO TO 19000                                                        ADVENT   1766
                                                                         ADVENT   1767
9282  SPK=198                                                            ADVENT   1768
      IF(TOTING(VASE))CALL DROP(VASE,LOC)                                ADVENT   1769
      PROP(VASE)=2                                                       ADVENT   1770
      FIXED(VASE)=-1                                                     ADVENT   1771
      GO TO 2011                                                         ADVENT   1772
                                                                         ADVENT   1773
C  WAKE.  ONLY USE IS TO DISTURB THE DWARVES.                            ADVENT   1774
                                                                         ADVENT   1775
9290  IF(OBJ.NE.DWARF.OR..NOT.CLOSED)GO TO 2011                          ADVENT   1776
      CALL RSPEAK(199)                                                   ADVENT   1777
      GO TO 19000                                                        ADVENT   1778
                                                                         ADVENT   1779
C  SUSPEND.  OFFER TO EXIT LEAVING THINGS RESTARTABLE, BUT REQUIRING A D ADVENT   1780
C  BEFORE RESTARTING (SO CAN*T SAVE THE WORLD BEFORE TRYING SOMETHING RI ADVENT   1781
C  UPON RESTARTING, SETUP=-1 CAUSES RETURN TO 8305 TO PICK UP AGAIN.     ADVENT   1782
                                                                         ADVENT   1783
8300  SPK=201                                                            ADVENT   1784
      IF(DEMO)GO TO 2011                                                 ADVENT   1785
      PRINT 8302,LATNCY                                                  ADVENT   1786
8302  FORMAT(1H ,/* I CAN SUSPEND YOUR ADVENTURE FOR YOU *,              ADVENT   1787
     +*SO THAT YOU CAN*,                                                 ADVENT   1788
     +* RESUME LATER, BUT*/* YOU WILL HAVE TO WAIT AT LEAST*,            ADVENT   1789
     +I3,* MINUTES BEFORE CONTINUING.*)                                  ADVENT   1790
      IF(.NOT.YES(200,54,54))GO TO 2012                                  ADVENT   1791
      CALL DATIME(SAVED,SAVET)                                           ADVENT   1792
      SETUP=-1                                                           ADVENT   1793
      CALL CIAO                                                          ADVENT   1794
                                                                         ADVENT   1795
8305  YEA=START(0)                                                       ADVENT   1796
      SETUP=3                                                            ADVENT   1797
      K=NULL                                                             ADVENT   1798
      GO TO 8                                                            ADVENT   1799
                                                                         ADVENT   1800
C  HOURS.  REPORT CURRENT NON-PRIME-TIME HOURS.                          ADVENT   1801
                                                                         ADVENT   1802
8310  CALL MSPEAK(6)                                                     ADVENT   1803
      CALL HOURS                                                         ADVENT   1804
      GOTO 2012                                                          ADVENT   1805
C   HINTS                                                                ADVENT   1806
                                                                         ADVENT   1807
C  COME HERE IF HE*S BEEN LONG ENOUGH AT REQUIRED LOC(S) FOR SOME UNUSED ADVENT   1808
C  HINT NUMBER IS IN VARIABLE "HINT".  BRANCH TO QUICK TEST FOR ADDITION ADVENT   1809
C  CONDITIONS, THEN COME BACK TO DO NEAT STUFF.  GO TO 40010 IF CONDITIO ADVENT   1810
C  MET AND WE WANT TO OFFER THE HINT.  GO TO 40020 TO CLEAR HINTLC BACK  ADVENT   1811
C  40030 TO TAKE NO ACTION YET.                                          ADVENT   1812
                                                                         ADVENT   1813
40000 GO TO (40400,40500,40600,40700,40800,40900)(HINT-3)                ADVENT   1814
C             CAVE  BIRD  SNAKE MAZE  DARK  WITT                         ADVENT   1815
      CALL BUG(27)                                                       ADVENT   1816
                                                                         ADVENT   1817
40010 HINTLC(HINT)=0                                                     ADVENT   1818
      IF(.NOT.YES(HINTS(HINT,3),0,54))GO TO 2602                         ADVENT   1819
      PRINT 40012,HINTS(HINT,2)                                          ADVENT   1820
40012 FORMAT(1H ,/* I AM PREPARED TO GIVE YOU A HINT, *,                 ADVENT   1821
     +* BUT IT WILL COST YOU*,I2,* POINTS.*)                             ADVENT   1822
      HINTED(HINT)=YES(175,HINTS(HINT,4),54)                             ADVENT   1823
      IF(HINTED(HINT).AND.LIMIT.GT.30)LIMIT=LIMIT+30*HINTS(HINT,2)       ADVENT   1824
40020 HINTLC(HINT)=0                                                     ADVENT   1825
40030 GO TO 2602                                                         ADVENT   1826
                                                                         ADVENT   1827
C  NOW FOR THE QUICK TESTS.  SEE DATABASE DESCRIPTION FOR ONE-LINE NOTES ADVENT   1828
                                                                         ADVENT   1829
40400 IF(PROP(GRATE).EQ.0.AND..NOT.HERE(KEYS))GO TO 40010                ADVENT   1830
      GO TO 40020                                                        ADVENT   1831
                                                                         ADVENT   1832
40500 IF(HERE(BIRD).AND.TOTING(ROD).AND.OBJ.EQ.BIRD)GO TO 40010          ADVENT   1833
      GO TO 40030                                                        ADVENT   1834
                                                                         ADVENT   1835
40600 IF(HERE(SNAKE).AND..NOT.HERE(BIRD))GO TO 40010                     ADVENT   1836
      GO TO 40020                                                        ADVENT   1837
                                                                         ADVENT   1838
40700 IF(ATLOC(LOC).EQ.0.AND.ATLOC(OLDLOC).EQ.0                          ADVENT   1839
     +.AND.ATLOC(OLDLC2).EQ.0.AND.HOLDNG.GT.1)GO TO 40010                ADVENT   1840
      GO TO 40020                                                        ADVENT   1841
                                                                         ADVENT   1842
40800 IF(PROP(EMRALD).NE.-1.AND.PROP(PYRAM).EQ.-1)GO TO 40010            ADVENT   1843
      GO TO 40020                                                        ADVENT   1844
                                                                         ADVENT   1845
40900 GO TO 40010                                                        ADVENT   1846
C   CAVE CLOSING AND SCORING                                             ADVENT   1847
                                                                         ADVENT   1848
                                                                         ADVENT   1849
C  THESE SECTIONS HANDLE THE CLOSING OF THE CAVE.  THE CAVE CLOSES "CLOC ADVENT   1850
C  TURNS AFTER THE LAST TREASURE HAS BEEN LOCATED (INCLUDING THE PIRATE* ADVENT   1851
C  CHEST, WHICH MAY OF COURSE NEVER SHOW UP).  NOTE THAT THE TREASURES N ADVENT   1852
C  HAVE BEEN TAKEN YET, JUST LOCATED.  HENCE CLOCK1 MUST BE LARGE ENOUGH ADVENT   1853
C  OUT OF THE CAVE (IT ONLY TICKS WHILE INSIDE THE CAVE).  WHEN IT HITS  ADVENT   1854
C  WE BRANCH TO 10000 TO START CLOSING THE CAVE, AND THEN SIT BACK AND W ADVENT   1855
C  HIM TO TRY TO GET OUT.  IF HE DOESN*T WITHIN CLOCK2 TURNS, WE CLOSE T ADVENT   1856
C  CAVE; IF HE DOES TRY, WE ASSUME HE PANICS, AND GIVE HIM A FEW ADDITIO ADVENT   1857
C  TURNS TO GET FRANTIC BEFORE WE CLOSE.  WHEN CLOCK2 HITS ZERO, WE BRAN ADVENT   1858
C  11000 TO TRANSPORT HIM INTO THE FINAL PUZZLE.  NOTE THAT THE PUZZLE D ADVENT   1859
C  UPON ALL SORTS OF RANDOM THINGS.  FOR INSTANCE, THERE MUST BE NO WATE ADVENT   1860
C  OIL, SINCE THERE ARE BEANSTALKS WHICH WE DON*T WANT TO BE ABLE TO WAT ADVENT   1861
C  SINCE THE CODE CAN*T HANDLE IT.  ALSO, WE CAN HAVE NO KEYS, SINCE THE ADVENT   1862
C  GRATE (HAVING MOVED THE FIXED OBJECT!) THERE SEPARATING HIM FROM ALL
C  TREASURES.  MOST OF THESE PROBLEMS ARISE FROM THE USE OF NEGATIVE PRO ADVENT   1864
C  NUMBERS TO SUPPRESS THE OBJECT DESCRIPTIONS UNTIL HE*S ACTUALLY MOVED ADVENT   1865
C  OBJECTS.                                                              ADVENT   1866
                                                                         ADVENT   1867
C  WHEN THE FIRST WARNING COMES, WE LOCK THE GRATE, DESTROY THE BRIDGE,  ADVENT   1868
C  ALL THE DWARVES (AND THE PIRATE), REMOVE THE TROLL AND BEAR (UNLESS D ADVENT   1869
C  AND SET "CLOSNG" TO TRUE.  LEAVE THE DRAGON; TOO MUCH TROUBLE TO MOVE ADVENT   1870
C  FROM NOW UNTIL CLOCK2 RUNS OUT, HE CANNOT UNLOCK THE GRATE, MOVE TO A ADVENT   1871
C  LOCATION OUTSIDE THE CAVE (LOC<9), OR CREATE THE BRIDGE.  NOR CAN HE  ADVENT   1872
C  RESURRECTED IF HE DIES.  NOTE THAT THE SNAKE IS ALREADY GONE, SINCE H ADVENT   1873
C  TO THE TREASURE ACCESSIBLE ONLY VIA THE HALL OF THE MT. KING.  ALSO,  ADVENT   1874
C  BEEN IN GIANT ROOM (TO GET EGGS), SO WE CAN REFER TO IT.  ALSO ALSO,  ADVENT   1875
C  GOTTEN THE PEARL, SO WE KNOW THE BIVALVE IS AN OYSTER.  *AND*, THE DW ADVENT   1876
C  MUST HAVE BEEN ACTIVATED, SINCE WE*VE FOUND CHEST.                    ADVENT   1877
                                                                         ADVENT   1878
10000 PROP(GRATE)=0                                                      ADVENT   1879
      PROP(FISSUR)=0                                                     ADVENT   1880
      DO 10010 I=1,6                                                     ADVENT   1881
      DSEEN(I)=.FALSE.                                                   ADVENT   1882
10010 DLOC(I)=0                                                          ADVENT   1883
      CALL MOVE(TROLL,0)                                                 ADVENT   1884
      CALL MOVE(TROLL+100,0)                                             ADVENT   1885
      CALL MOVE(TROLL2,PLAC(TROLL))                                      ADVENT   1886
      CALL MOVE(TROLL2+100,FIXD(TROLL))                                  ADVENT   1887
      CALL JUGGLE(CHASM)                                                 ADVENT   1888
      IF(PROP(BEAR).NE.3)CALL DSTROY(BEAR)                               ADVENT   1889
      PROP(CHAIN)=0                                                      ADVENT   1890
      FIXED(CHAIN)=0                                                     ADVENT   1891
      PROP(AXE)=0                                                        ADVENT   1892
      FIXED(AXE)=0                                                       ADVENT   1893
      CALL RSPEAK(129)                                                   ADVENT   1894
      CLOCK1=-1                                                          ADVENT   1895
      CLOSNG=.TRUE.                                                      ADVENT   1896
      GO TO 19999                                                        ADVENT   1897
                                                                         ADVENT   1898
C  ONCE HE*S PANICKED, AND CLOCK2 HAS RUN OUT, WE COME HERE TO SET UP TH ADVENT   1899
C  STORAGE ROOM.  THE ROOM HAS TWO LOCS, HARDWIRED AS 115 (NE) AND 116 ( ADVENT   1900
C  AT THE NE END, WE PLACE EMPTY BOTTLES, A NURSERY OF PLANTS, A BED OF  ADVENT   1901
C  OYSTERS, A PILE OF LAMPS, RODS WITH STARS, SLEEPING DWARVES, AND HIM. ADVENT   1902
C  THE SW END WE PLACE GRATE OVER TREASURES, SNAKE PIT, COVEY OF CAGED B ADVENT   1903
C  MORE RODS, AND PILLOWS.  A MIRROR STRETCHES ACROSS ONE WALL.  MANY OF ADVENT   1904
C  OBJECTS COME FROM KNOWN LOCATIONS AND/OR STATES (E.G. THE SNAKE IS KN ADVENT   1905
C  HAVE BEEN DESTROYED AND NEEDN*T BE CARRIED AWAY FROM ITS OLD "PLACE") ADVENT   1906
C  MAKING THE VARIOUS OBJECTS BE HANDLED DIFFERENTLY.  WE ALSO DROP ALL  ADVENT   1907
C  OBJECTS HE MIGHT BE CARRYING (LEST HE HAVE SOME WHICH COULD CAUSE TRO ADVENT   1908
C  SUCH AS THE KEYS).  WE DESCRIBE THE FLASH OF LIGHT AND TRUNDLE BACK.  ADVENT   1909
                                                                         ADVENT   1910
11000 PROP(BOTTLE)=PUT(BOTTLE,115,1)                                     ADVENT   1911
      PROP(PLANT)=PUT(PLANT,115,0)                                       ADVENT   1912
      PROP(OYSTER)=PUT(OYSTER,115,0)                                     ADVENT   1913
      PROP(LAMP)=PUT(LAMP,115,0)                                         ADVENT   1914
      PROP(ROD)=PUT(ROD,115,0)                                           ADVENT   1915
      PROP(DWARF)=PUT(DWARF,115,0)                                       ADVENT   1916
      LOC=115                                                            ADVENT   1917
      OLDLOC=115                                                         ADVENT   1918
      NEWLOC=115                                                         ADVENT   1919
                                                                         ADVENT   1920
C  LEAVE THE GRATE WITH NORMAL (NON-NEGATIVE PROPERTY).                  ADVENT   1921
                                                                         ADVENT   1922
      FOO=PUT(GRATE,116,0)                                               ADVENT   1923
      PROP(SNAKE)=PUT(SNAKE,116,1)                                       ADVENT   1924
      PROP(BIRD)=PUT(BIRD,116,1)                                         ADVENT   1925
      PROP(CAGE)=PUT(CAGE,116,0)                                         ADVENT   1926
      PROP(ROD2)=PUT(ROD2,116,0)                                         ADVENT   1927
      PROP(PILLOW)=PUT(PILLOW,116,0)                                     ADVENT   1928
                                                                         ADVENT   1929
      PROP(MIRROR)=PUT(MIRROR,115,0)                                     ADVENT   1930
      FIXED(MIRROR)=116                                                  ADVENT   1931
                                                                         ADVENT   1932
      DO 11010 I=1,100                                                   ADVENT   1933
11010 IF(TOTING(I))CALL DSTROY(I)                                        ADVENT   1934
                                                                         ADVENT   1935
      CALL RSPEAK(132)                                                   ADVENT   1936
      CLOSED=.TRUE.                                                      ADVENT   1937
      GO TO 2                                                            ADVENT   1938
                                                                         ADVENT   1939
C  ANOTHER WAY WE CAN FORCE AN END TO THINGS IS BY HAVING THE LAMP GIVE  ADVENT   1940
C  WHEN IT GETS CLOSE, WE COME HERE TO WARN HIM.  WE  GO TO  12000 IF TH ADVENT   1941
C  AND FRESH BATTERIES ARE HERE, IN WHICH CASE WE REPLACE THE BATTERIES  ADVENT   1942
C  CONTINUE.  12200 IS FOR OTHER CASES OF LAMP DYING.  12400 IS WHEN IT  ADVENT   1943
C  OUT, AND 12600 IS IF HE*S WANDERED OUTSIDE AND THE LAMP IS USED UP, I ADVENT   1944
C  CASE WE FORCE HIM TO GIVE UP.                                         ADVENT   1945
                                                                         ADVENT   1946
12000 CALL RSPEAK(188)                                                   ADVENT   1947
      PROP(BATTER)=1                                                     ADVENT   1948
      IF(TOTING(BATTER))CALL DROP(BATTER,LOC)                            ADVENT   1949
      LIMIT=LIMIT+2500                                                   ADVENT   1950
      LMWARN=.FALSE.                                                     ADVENT   1951
      GO TO 19999                                                        ADVENT   1952
                                                                         ADVENT   1953
12200 IF(LMWARN.OR..NOT.HERE(LAMP))GO TO 19999                           ADVENT   1954
      LMWARN=.TRUE.                                                      ADVENT   1955
      SPK=187                                                            ADVENT   1956
      IF(PLACE(BATTER).EQ.0)SPK=183                                      ADVENT   1957
      IF(PROP(BATTER).EQ.1)SPK=189                                       ADVENT   1958
      CALL RSPEAK(SPK)                                                   ADVENT   1959
      GO TO 19999                                                        ADVENT   1960
                                                                         ADVENT   1961
12400 LIMIT=-1                                                           ADVENT   1962
      PROP(LAMP)=0                                                       ADVENT   1963
      IF(HERE(LAMP))CALL RSPEAK(184)                                     ADVENT   1964
      GO TO 19999                                                        ADVENT   1965
                                                                         ADVENT   1966
12600 CALL RSPEAK(185)                                                   ADVENT   1967
      GAVEUP=.TRUE.                                                      ADVENT   1968
      GO TO 20000                                                        ADVENT   1969
                                                                         ADVENT   1970
C  AND, OF COURSE, DEMO GAMES ARE ENDED BY THE WIZARD.                   ADVENT   1971
                                                                         ADVENT   1972
13000 CALL MSPEAK(1)                                                     ADVENT   1973
      GO TO 20000                                                        ADVENT   1974
                                                                         ADVENT   1975
C  OH DEAR, HE*S DISTURBED THE DWARVES.                                  ADVENT   1976
                                                                         ADVENT   1977
19000 CALL RSPEAK(136)                                                   ADVENT   1978
                                                                         ADVENT   1979
C  EXIT CODE.  WILL EVENTUALLY INCLUDE SCORING.  FOR NOW, HOWEVER, ...   ADVENT   1980
                                                                         ADVENT   1981
C  THE PRESENT SCORING ALGORITHM IS AS FOLLOWS:                          ADVENT   1982
C     OBJECTIVE:          POINTS:        PRESENT TOTAL POSSIBLE:         ADVENT   1983
C  GETTING WELL INTO CAVE   25                    25                     ADVENT   1984
C  EACH TREASURE < CHEST    12                    60                     ADVENT   1985
C  TREASURE CHEST ITSELF    14                    14                     ADVENT   1986
C  EACH TREASURE > CHEST    16                   144                     ADVENT   1987
C  SURVIVING             (MAX-NUM)*10             30                     ADVENT   1988
C  NOT QUITTING              4                     4                     ADVENT   1989
C  REACHING "CLOSNG"        25                    25                     ADVENT   1990
C  "CLOSED": QUIT/KILLED    10                                           ADVENT   1991
C            KLUTZED        25                                           ADVENT   1992
C            WRONG WAY      30                                           ADVENT   1993
C            SUCCESS        45                    45                     ADVENT   1994
C  CAME TO WITT*S END        1                     1                     ADVENT   1995
C  ROUND OUT THE TOTAL       2                     2                     ADVENT   1996
C                                       TOTAL:   350                     ADVENT   1997
C  (POINTS CAN ALSO BE DEDUCTED FOR USING HINTS.)                        ADVENT   1998
                                                                         ADVENT   1999
20000 SCORE=0                                                            ADVENT   2000
      MXSCOR=0                                                           ADVENT   2001
                                                                         ADVENT   2002
C  FIRST TALLY UP THE TREASURES.  MUST BE IN BUILDING AND NOT BROKEN.    ADVENT   2003
C  GIVE THE POOR GUY 2 POINTS JUST FOR FINDING EACH TREASURE.            ADVENT   2004
                                                                         ADVENT   2005
      DO 20010 I=50,MAXTRS                                               ADVENT   2006
      IF(PTEXT(I).EQ.0)GO TO 20010                                       ADVENT   2007
      K=12                                                               ADVENT   2008
      IF(I.EQ.CHEST)K=14                                                 ADVENT   2009
      IF(I.GT.CHEST)K=16                                                 ADVENT   2010
      IF(PROP(I).GE.0)SCORE=SCORE+2                                      ADVENT   2011
      IF(PLACE(I).EQ.3.AND.PROP(I).EQ.0)SCORE=SCORE+K-2                  ADVENT   2012
      MXSCOR=MXSCOR+K                                                    ADVENT   2013
20010 CONTINUE                                                           ADVENT   2014
                                                                         ADVENT   2015
C  NOW LOOK AT HOW HE FINISHED AND HOW FAR HE GOT.  MAXDIE AND NUMDIE TE ADVENT   2016
C  HOW WELL HE SURVIVED.  GAVEUP SAYS WHETHER HE EXITED VIA QUIT.  DFLAG ADVENT   2017
C  TELL US IF HE EVER GOT SUITABLY DEEP INTO THE CAVE.  CLOSNG STILL IND ADVENT   2018
C  WHETHER HE REACHED THE ENDGAME.  AND IF HE GOT AS FAR AS "CAVE CLOSED ADVENT   2019
C  (INDICATED BY "CLOSED"), THEN BONUS IS ZERO FOR MUNDANE EXITS OR 133, ADVENT   2020
C  135 IF HE BLEW IT (SO TO SPEAK).                                      ADVENT   2021
                                                                         ADVENT   2022
      SCORE=SCORE+(MAXDIE-NUMDIE)*10                                     ADVENT   2023
      MXSCOR=MXSCOR+MAXDIE*10                                            ADVENT   2024
      IF(.NOT.(SCORNG.OR.GAVEUP))SCORE=SCORE+4                           ADVENT   2025
      MXSCOR=MXSCOR+4                                                    ADVENT   2026
      IF(DFLAG.NE.0)SCORE=SCORE+25                                       ADVENT   2027
      MXSCOR=MXSCOR+25                                                   ADVENT   2028
      IF(CLOSNG)SCORE=SCORE+25                                           ADVENT   2029
      MXSCOR=MXSCOR+25                                                   ADVENT   2030
      IF(.NOT.CLOSED)GO TO 20020                                         ADVENT   2031
      IF(BONUS.EQ.0)SCORE=SCORE+10                                       ADVENT   2032
      IF(BONUS.EQ.135)SCORE=SCORE+25                                     ADVENT   2033
      IF(BONUS.EQ.134)SCORE=SCORE+30                                     ADVENT   2034
      IF(BONUS.EQ.133)SCORE=SCORE+45                                     ADVENT   2035
20020 MXSCOR=MXSCOR+45                                                   ADVENT   2036
                                                                         ADVENT   2037
C  DID HE COME TO WITT*S END AS HE SHOULD?                               ADVENT   2038
                                                                         ADVENT   2039
      IF(PLACE(MAGZIN).EQ.108)SCORE=SCORE+1                              ADVENT   2040
      MXSCOR=MXSCOR+1                                                    ADVENT   2041
                                                                         ADVENT   2042
C  ROUND IT OFF.                                                         ADVENT   2043
                                                                         ADVENT   2044
      SCORE=SCORE+2                                                      ADVENT   2045
      MXSCOR=MXSCOR+2                                                    ADVENT   2046
                                                                         ADVENT   2047
C  DEDUCT POINTS FOR HINTS.  HINTS < 4 ARE SPECIAL; SEE DATABASE DESCRIP ADVENT   2048
                                                                         ADVENT   2049
      DO 20030 I=1,HNTMAX                                                ADVENT   2050
20030 IF(HINTED(I))SCORE=SCORE-HINTS(I,2)                                ADVENT   2051
                                                                         ADVENT   2052
C  RETURN TO SCORE COMMAND IF THAT*S WHERE WE CAME FROM.                 ADVENT   2053
                                                                         ADVENT   2054
      IF(SCORNG)GO TO 8241                                               ADVENT   2055
                                                                         ADVENT   2056
C  THAT SHOULD BE GOOD ENOUGH.  LET*S TELL HIM ALL ABOUT IT.             ADVENT   2057
                                                                         ADVENT   2058
      PRINT 20100,SCORE,MXSCOR,TURNS                                     ADVENT   2059
20100 FORMAT(1H ,///* YOU SCORED*,I4,* OUT OF A POSSIBLE*,I4,            ADVENT   2060
     +*, USING*,I5,* TURNS.*)                                            ADVENT   2061
                                                                         ADVENT   2062
      DO 20200 I=1,CLSSES                                                ADVENT   2063
      IF(CVAL(I).GE.SCORE)GO TO 20210                                    ADVENT   2064
20200 CONTINUE                                                           ADVENT   2065
      PRINT 20202                                                        ADVENT   2066
20202 FORMAT(1H ,/* YOU JUST WENT OFF MY SCALE!!*/)
      GO TO 25000                                                        ADVENT   2068
                                                                         ADVENT   2069
20210 CALL SPEAK(CTEXT(I))                                               ADVENT   2070
      IF(I.EQ.CLSSES-1)GO TO 20220                                       ADVENT   2071
      K=CVAL(I)+1-SCORE                                                  ADVENT   2072
      KK=2HS.                                                            ADVENT   2073
      IF(K.EQ.1)KK=2H.                                                   ADVENT   2074
      PRINT 20212,K,KK                                                   ADVENT   2075
20212 FORMAT(1H ,/* TO ACHIEVE THE NEXT HIGHER RATING, YOU NEED*,I3,     ADVENT   2076
     +* MORE POINT*,A2/)                                                 ADVENT   2077
      GO TO 25000                                                        ADVENT   2078
                                                                         ADVENT   2079
20220 PRINT 20222                                                        ADVENT   2080
20222 FORMAT(1H ,/* TO ACHIEVE THE NEXT HIGHER RATING *,                 ADVENT   2081
     +*WOULD BE A NEAT TRICK!*//* CONGRATULATIONS!!*/)
                                                                         ADVENT   2083
25000 CALL EXITNM
                                                                         ADVENT   2085
                                                                         ADVENT   2086
      END                                                                ADVENT   2087
      SUBROUTINE SPEAK(N)                                                SPEAK       2
                                                                         SPEAK       3
C  PRINT THE MESSAGE WHICH STARTS AT LINES(N).  PRECEDE IT WITH A BLANK  SPEAK       4
C  UNLESS BLKLIN IS FALSE.                                               SPEAK       5
                                                                         SPEAK       6
      IMPLICIT INTEGER(A-Z)                                              SPEAK       7
      LOGICAL BLKLIN                                                     SPEAK       8
      COMMON   /TXTCOM/ RTEXT,LINES                                      SPEAK       9
      COMMON   /BLKCOM/ BLKLIN                                           SPEAK      10
      DIMENSION RTEXT(205),LINES(9650)                                   SPEAK      11
                                                                         SPEAK      12
      IF(N.EQ.0)RETURN                                                   SPEAK      13
      IF(LINES(N+1).EQ.3H>$<)RETURN                                      SPEAK      14
      IF(BLKLIN)PRINT 2                                                  SPEAK      15
      K=N                                                                SPEAK      16
1     L=IABS(LINES(K))-1                                                 SPEAK      17
      K=K+1                                                              SPEAK      18
      PRINT 2,(LINES(I),I=K,L)                                           SPEAK      19
2     FORMAT(1H ,14A5)                                                   SPEAK      20
      K=L+1                                                              SPEAK      21
      IF(LINES(K).GE.0)GOTO 1                                            SPEAK      22
      RETURN                                                             SPEAK      23
      END                                                                SPEAK      24
                                                                         SPEAK      25
                                                                         SPEAK      26
                                                                         SPEAK      27
      SUBROUTINE PSPEAK(MSG,SKIP)                                        PSPEAK      2
                                                                         PSPEAK      3
C  FIND THE SKIP+1ST MESSAGE FROM MSG AND PRINT IT.  MSG SHOULD BE THE I PSPEAK      4
C  THE INVENTORY MESSAGE FOR OBJECT.  (INVEN+N+1 MESSAGE IS PROP=N MESSA PSPEAK      5
                                                                         PSPEAK      6
      IMPLICIT INTEGER(A-Z)                                              PSPEAK      7
      COMMON   /TXTCOM/ RTEXT,LINES                                      PSPEAK      8
      COMMON   /PTXCOM/ PTEXT                                            PSPEAK      9
      DIMENSION RTEXT(205),LINES(9650),PTEXT(100)                        PSPEAK     10
                                                                         PSPEAK     11
      M=PTEXT(MSG)                                                       PSPEAK     12
      IF(SKIP.LT.0)GOTO 9                                                PSPEAK     13
      NSKIP=SKIP+1                                                       PSPEAK     14
      DO 3 I=1,NSKIP                                                     PSPEAK     15
1     M=IABS(LINES(M))                                                   PSPEAK     16
      IF(LINES(M).GE.0)GOTO 1                                            PSPEAK     17
3     CONTINUE                                                           PSPEAK     18
9     CALL SPEAK(M)                                                      PSPEAK     19
      RETURN                                                             PSPEAK     20
      END                                                                PSPEAK     21
                                                                         PSPEAK     22
                                                                         PSPEAK     23
                                                                         PSPEAK     24
      SUBROUTINE RSPEAK(I)                                               RSPEAK      2
                                                                         RSPEAK      3
C  PRINT THE I-TH "RANDOM" MESSAGE (SECTION 6 OF DATABASE).              RSPEAK      4
                                                                         RSPEAK      5
      IMPLICIT INTEGER(A-Z)                                              RSPEAK      6
      COMMON   /TXTCOM/ RTEXT                                            RSPEAK      7
      DIMENSION RTEXT(205)                                               RSPEAK      8
                                                                         RSPEAK      9
      IF(I.NE.0)CALL SPEAK(RTEXT(I))                                     RSPEAK     10
      RETURN                                                             RSPEAK     11
      END                                                                RSPEAK     12
                                                                         RSPEAK     13
                                                                         RSPEAK     14
                                                                         RSPEAK     15
      SUBROUTINE MSPEAK(I)                                               MSPEAK      2
                                                                         MSPEAK      3
C  PRINT THE I-TH "MAGIC" MESSAGE (SECTION 12 OF DATABASE).              MSPEAK      4
                                                                         MSPEAK      5
      IMPLICIT INTEGER(A-Z)                                              MSPEAK      6
      COMMON   /MTXCOM/ MTEXT                                            MSPEAK      7
      DIMENSION MTEXT(35)                                                MSPEAK      8
                                                                         MSPEAK      9
      IF(I.NE.0)CALL SPEAK(MTEXT(I))                                     MSPEAK     10
      RETURN                                                             MSPEAK     11
      END                                                                MSPEAK     12
                                                                         MSPEAK     13
                                                                         MSPEAK     14
                                                                         MSPEAK     15
      SUBROUTINE GETIN(WORD1,WORD1X,WORD2,WORD2X)                        GETIN       2
                                                                         GETIN       3
C  GET A COMMAND FROM THE ADVENTURER.  SNARF OUT THE FIRST WORD, PAD IT  GETIN       4
C  BLANKS, AND RETURN IT IN WORD1.  CHARS 6 THRU 10 ARE RETURNED IN WORD GETIN       5
C  CASE WE NEED TO PRINT OUT THE WHOLE WORD IN AN ERROR MESSAGE.  ANY NU GETIN       6
C  BLANKS MAY FOLLOW THE WORD.  IF A SECOND WORD APPEARS, IT IS RETURNED GETIN       7
C  WORD2 (CHARS 6 THRU 10 IN WORD2X), ELSE WORD2 IS SET TO ZERO.         GETIN       8
                                                                         GETIN       9
      IMPLICIT INTEGER(A-Z)                                              GETIN      10
      LOGICAL BLKLIN                                                     GETIN      11
      COMMON   /BLKCOM/ BLKLIN                                           GETIN      12
      DIMENSION CHARS(40)
      DATA CHARS /40*1R /
      
      IF(BLKLIN) PRINT 9020
9020  FORMAT(1X)
      READ 8010,(CHARS(J),J=1,30)
8010  FORMAT(40R1)
      INDEX = 1
      CALL GETIN1(CHARS,INDEX,WORD1,WORD1X)
      IF(WORD1.EQ.0) WORD1 = 1H
      CALL GETIN1(CHARS,INDEX,WORD2,WORD2X)
      RETURN                                                             GETIN      50
      END                                                                GETIN      51
                                                                         GETIN      52
                                                                         GETIN      53
                                                                         GETIN      54
      LOGICAL FUNCTION YES(X,Y,Z)                                        YES         2
                                                                         YES         3
C  CALL YESX (BELOW) WITH MESSAGES FROM SECTION 6.                       YES         4
                                                                         YES         5
      IMPLICIT INTEGER(A-Z)                                              YES         6
      EXTERNAL RSPEAK                                                    YES         7
      LOGICAL YESX                                                       YES         8
                                                                         YES         9
      YES=YESX(X,Y,Z,RSPEAK)                                             YES        10
      RETURN                                                             YES        11
      END                                                                YES        12
                                                                         YES        13
                                                                         YES        14
                                                                         YES        15
      LOGICAL FUNCTION YESM(X,Y,Z)                                       YESM        2
                                                                         YESM        3
C  CALL YESX (BELOW) WITH MESSAGES FROM SECTION 12.                      YESM        4
                                                                         YESM        5
      IMPLICIT INTEGER(A-Z)                                              YESM        6
      EXTERNAL MSPEAK                                                    YESM        7
      LOGICAL YESX                                                       YESM        8
                                                                         YESM        9
      YESM=YESX(X,Y,Z,MSPEAK)                                            YESM       10
      RETURN                                                             YESM       11
      END                                                                YESM       12
                                                                         YESM       13
                                                                         YESM       14
                                                                         YESM       15
      LOGICAL FUNCTION YESX(X,Y,Z,SPK)                                   YESX        2
                                                                         YESX        3
C  PRINT MESSAGE X, WAIT FOR YES/NO ANSWER.  IF YES, PRINT Y AND LEAVE Y YESX        4
C  TRUE; IF NO, PRINT Z AND LEAVE YEA FALSE.  SPK IS EITHER RSPEAK OR MS YESX        5
                                                                         YESX        6
      IMPLICIT INTEGER(A-Z)                                              YESX        7
                                                                         YESX        8
1     IF(X.NE.0)CALL SPK(X)                                              YESX        9
      CALL GETIN(REPLY,JUNK1,JUNK2,JUNK3)                                YESX       10
      IF(REPLY.EQ.3HYES.OR.REPLY.EQ.1HY)GOTO 10                          YESX       11
      IF(REPLY.EQ.2HNO.OR.REPLY.EQ.1HN)GOTO 20                           YESX       12
      PRINT 9                                                            YESX       13
9     FORMAT(/* PLEASE ANSWER THE QUESTION.*)                            YESX       14
      GOTO 1                                                             YESX       15
10    YESX=.TRUE.                                                        YESX       16
      IF(Y.NE.0)CALL SPK(Y)                                              YESX       17
      RETURN                                                             YESX       18
20    YESX=(.FALSE.)                                                     YESX       19
      IF(Z.NE.0)CALL SPK(Z)                                              YESX       20
      RETURN                                                             YESX       21
      END                                                                YESX       22
                                                                         YESX       23
                                                                         YESX       24
                                                                         YESX       25
      SUBROUTINE A5TOA1(A,B,C,CHARS,LENG)                                A5TOA1      2
                                                                         A5TOA1      3
C  A AND B CONTAIN A 1- TO 9-CHARACTER WORD IN A5 FORMAT, C CONTAINS ANO A5TOA1      4
C  WORD AND/OR PUNCTUATION.  THEY ARE UNPACKED TO ONE CHARACTER PER WORD A5TOA1      5
C  ARRAY "CHARS", WITH EXACTLY ONE BLANK BETWEEN B AND C (OR NONE, IF C  A5TOA1      6
C  THE INDEX OF THE LAST NON-BLANK CHAR IN CHARS IS RETURNED IN LENG.    A5TOA1      7
                                                                         A5TOA1      8
      IMPLICIT INTEGER(A-Z)                                              A5TOA1      9
      DIMENSION CHARS(20),WORDS(3)                                       A5TOA1     10
      DATA MASK,BLANK/77000000000000000000B,1H /
                                                                         A5TOA1     12
      WORDS(1)=A                                                         A5TOA1     13
      WORDS(2)=B                                                         A5TOA1     14
      WORDS(3)=C                                                         A5TOA1     15
      POSN=1                                                             A5TOA1     16
      DO 1 WORD=1,3                                                      A5TOA1     17
      IF(WORD.EQ.2.AND.POSN.NE.6)GOTO 1                                  A5TOA1     18
C**   IF(WORD.EQ.3.AND.C.LT.0)POSN=POSN+1
      DO 2 CH=1,5                                                        A5TOA1     20
      CHARS(POSN)=(WORDS(WORD).AND.MASK)+(BLANK-(BLANK.AND.MASK))        A5TOA1     21
      LENG=POSN                                                          A5TOA1     23
      WORDS(WORD)=SHIFT(WORDS(WORD),6)
      POSN=POSN+1
      IF(CHARS(POSN-1).EQ.BLANK)GOTO 1
2     CONTINUE
1     CONTINUE                                                           A5TOA1     26
      IF(CHARS(LENG).EQ.BLANK)LENG=LENG-1
      RETURN                                                             A5TOA1     27
      END                                                                A5TOA1     28
C   DATA STRUCTURE ROUTINES (VOCAB, DSTROY, JUGGLE, MOVE, PUT, CARRY, DR A5TOA1     29
      INTEGER FUNCTION VOCAB(ID,INIT)                                    VOCAB       2
                                                                         VOCAB       3
                                                                         VOCAB       4
C  LOOK UP ID IN THE VOCABULARY (ATAB) AND RETURN ITS "DEFINITION" (KTAB VOCAB       5
C  -1 IF NOT FOUND.  IF INIT IS POSITIVE, THIS IS AN INITIALISATION CALL VOCAB       6
C  UP A KEYWORD VARIABLE, AND NOT FINDING IT CONSTITUTES A BUG.  IT ALSO VOCAB       7
C  THAT ONLY KTAB VALUES WHICH TAKEN OVER 1000 EQUAL INIT MAY BE CONSIDE VOCAB       8
C  (THUS "STEPS", WHICH IS A MOTION VERB AS WELL AS AN OBJECT, MAY BE LO VOCAB       9
C  AS AN OBJECT.)  AND IT ALSO MEANS THE KTAB VALUE IS TAKEN MOD 1000.   VOCAB      10
                                                                         VOCAB      11
      IMPLICIT INTEGER(A-Z)                                              VOCAB      12
      COMMON   /VOCCOM/ KTAB,ATAB,TABSIZ                                 VOCAB      13
      DIMENSION KTAB(300),ATAB(300)                                      VOCAB      14
                                                                         VOCAB      15
      HASH = XOR(ID,5HPHROG)
      DO 1 I=1,TABSIZ                                                    VOCAB      17
      IF(KTAB(I).EQ.-1)GOTO 2                                            VOCAB      18
      IF(INIT.GE.0.AND.KTAB(I)/1000.NE.INIT)GOTO 1                       VOCAB      19
      IF(ATAB(I).EQ.HASH)GOTO 3                                          VOCAB      20
1     CONTINUE                                                           VOCAB      21
      CALL BUG(21)                                                       VOCAB      22
                                                                         VOCAB      23
2     VOCAB=-1                                                           VOCAB      24
      IF(INIT.LT.0)RETURN                                                VOCAB      25
      PRINT 9000,ID
9000  FORMAT(" COULD NOT FIND THE WORD ",A5)
      CALL BUG(5)                                                        VOCAB      26
                                                                         VOCAB      27
3     VOCAB=KTAB(I)                                                      VOCAB      28
      IF(INIT.GE.0)VOCAB=MOD(VOCAB,1000)                                 VOCAB      29
      RETURN                                                             VOCAB      30
      END                                                                VOCAB      31
                                                                         VOCAB      32
                                                                         VOCAB      33
                                                                         VOCAB      34
      SUBROUTINE DSTROY(OBJECT)                                          DSTROY      2
                                                                         DSTROY      3
C  PERMANENTLY ELIMINATE "OBJECT" BY MOVING TO A NON-EXISTENT LOCATION.  DSTROY      4
                                                                         DSTROY      5
      IMPLICIT INTEGER(A-Z)                                              DSTROY      6
                                                                         DSTROY      7
      CALL MOVE(OBJECT,0)                                                DSTROY      8
      RETURN                                                             DSTROY      9
      END                                                                DSTROY     10
                                                                         DSTROY     11
                                                                         DSTROY     12
                                                                         DSTROY     13
      SUBROUTINE JUGGLE(OBJECT)                                          JUGGLE      2
                                                                         JUGGLE      3
C  JUGGLE AN OBJECT BY PICKING IT UP AND PUTTING IT DOWN AGAIN, THE PURP JUGGLE      4
C  BEING TO GET THE OBJECT TO THE FRONT OF THE CHAIN OF THINGS AT ITS LO JUGGLE      5
                                                                         JUGGLE      6
      IMPLICIT INTEGER(A-Z)                                              JUGGLE      7
      COMMON   /PLACOM/ ATLOC,LINK,PLACE,FIXED,HOLDNG                    JUGGLE      8
      DIMENSION ATLOC(150),LINK(200),PLACE(100),FIXED(100)               JUGGLE      9
                                                                         JUGGLE     10
      I=PLACE(OBJECT)                                                    JUGGLE     11
      J=FIXED(OBJECT)                                                    JUGGLE     12
      CALL MOVE(OBJECT,I)                                                JUGGLE     13
      CALL MOVE(OBJECT+100,J)                                            JUGGLE     14
      RETURN                                                             JUGGLE     15
      END                                                                JUGGLE     16
                                                                         JUGGLE     17
                                                                         JUGGLE     18
                                                                         JUGGLE     19
      SUBROUTINE MOVE(OBJECT,WHERE)                                      MOVE        2
                                                                         MOVE        3
C  PLACE ANY OBJECT ANYWHERE BY PICKING IT UP AND DROPPING IT.  MAY ALRE MOVE        4
C  TOTING, IN WHICH CASE THE CARRY IS A NO-OP.  MUSTN*T PICK UP OBJECTS  MOVE        5
C  ARE NOT AT ANY LOC, SINCE CARRY WANTS TO REMOVE OBJECTS FROM ATLOC CH MOVE        6
                                                                         MOVE        7
      IMPLICIT INTEGER(A-Z)                                              MOVE        8
      COMMON   /PLACOM/ ATLOC,LINK,PLACE,FIXED,HOLDNG                    MOVE        9
      DIMENSION ATLOC(150),LINK(200),PLACE(100),FIXED(100)               MOVE       10
                                                                         MOVE       11
      IF(OBJECT.GT.100)GOTO 1                                            MOVE       12
      FROM=PLACE(OBJECT)                                                 MOVE       13
      GOTO 2                                                             MOVE       14
1     FROM=FIXED(OBJECT-100)                                             MOVE       15
2     IF(FROM.GT.0.AND.FROM.LE.300)CALL CARRY(OBJECT,FROM)               MOVE       16
      CALL DROP(OBJECT,WHERE)                                            MOVE       17
      RETURN                                                             MOVE       18
      END                                                                MOVE       19
                                                                         MOVE       20
                                                                         MOVE       21
                                                                         MOVE       22
      INTEGER FUNCTION PUT(OBJECT,WHERE,PVAL)                            PUT         2
                                                                         PUT         3
C  PUT IS THE SAME AS MOVE, EXCEPT IT RETURNS A VALUE USED TO SET UP THE PUT         4
C  NEGATED PROP VALUES FOR THE REPOSITORY OBJECTS.                       PUT         5
                                                                         PUT         6
      IMPLICIT INTEGER(A-Z)                                              PUT         7
                                                                         PUT         8
      CALL MOVE(OBJECT,WHERE)                                            PUT         9
      PUT=(-1)-PVAL                                                      PUT        10
      RETURN                                                             PUT        11
      END                                                                PUT        12
                                                                         PUT        13
                                                                         PUT        14
                                                                         PUT        15
      SUBROUTINE CARRY(OBJECT,WHERE)                                     CARRY       2
                                                                         CARRY       3
C  START TOTING AN OBJECT, REMOVING IT FROM THE LIST OF THINGS AT ITS FO CARRY       4
C  LOCATION.  INCR HOLDNG UNLESS IT WAS ALREADY BEING TOTED.  IF OBJECT> CARRY       5
C  (MOVING "FIXED" SECOND LOC), DON*T CHANGE PLACE OR HOLDNG.            CARRY       6
                                                                         CARRY       7
      IMPLICIT INTEGER(A-Z)                                              CARRY       8
      COMMON   /PLACOM/ ATLOC,LINK,PLACE,FIXED,HOLDNG                    CARRY       9
      DIMENSION ATLOC(150),LINK(200),PLACE(100),FIXED(100)               CARRY      10
                                                                         CARRY      11
      IF(OBJECT.GT.100)GOTO 5                                            CARRY      12
      IF(PLACE(OBJECT).EQ.-1)RETURN                                      CARRY      13
      PLACE(OBJECT)=-1                                                   CARRY      14
      HOLDNG=HOLDNG+1                                                    CARRY      15
5     IF(ATLOC(WHERE).NE.OBJECT)GOTO 6                                   CARRY      16
      ATLOC(WHERE)=LINK(OBJECT)                                          CARRY      17
      RETURN                                                             CARRY      18
6     TEMP=ATLOC(WHERE)                                                  CARRY      19
7     IF(LINK(TEMP).EQ.OBJECT)GOTO 8                                     CARRY      20
      TEMP=LINK(TEMP)                                                    CARRY      21
      GOTO 7                                                             CARRY      22
8     LINK(TEMP)=LINK(OBJECT)                                            CARRY      23
      RETURN                                                             CARRY      24
      END                                                                CARRY      25
                                                                         CARRY      26
                                                                         CARRY      27
                                                                         CARRY      28
      SUBROUTINE DROP(OBJECT,WHERE)                                      DROP        2
                                                                         DROP        3
C  PLACE AN OBJECT AT A GIVEN LOC, PREFIXING IT ONTO THE ATLOC LIST.  DE DROP        4
C  HOLDNG IF THE OBJECT WAS BEING TOTED.                                 DROP        5
                                                                         DROP        6
      IMPLICIT INTEGER(A-Z)                                              DROP        7
      COMMON   /PLACOM/ ATLOC,LINK,PLACE,FIXED,HOLDNG                    DROP        8
      DIMENSION ATLOC(150),LINK(200),PLACE(100),FIXED(100)               DROP        9
                                                                         DROP       10
      IF(OBJECT.GT.100)GOTO 1                                            DROP       11
      IF(PLACE(OBJECT).EQ.-1)HOLDNG=HOLDNG-1                             DROP       12
      PLACE(OBJECT)=WHERE                                                DROP       13
      GOTO 2                                                             DROP       14
1     FIXED(OBJECT-100)=WHERE                                            DROP       15
2     IF(WHERE.LE.0)RETURN                                               DROP       16
      LINK(OBJECT)=ATLOC(WHERE)                                          DROP       17
      ATLOC(WHERE)=OBJECT                                                DROP       18
      RETURN                                                             DROP       19
      END                                                                DROP       20
      LOGICAL FUNCTION START(DUMMY)                                      START       2
                                                                         START       3
                                                                         START       4
C  CHECK TO SEE IF THIS IS "PRIME TIME".  IF SO, ONLY WIZARDS MAY PLAY,  START       5
C  OTHERS MAY BE ALLOWED A SHORT GAME FOR DEMONSTRATION PURPOSES.  IF SE START       6
C  WE*RE CONTINUING FROM A SAVED GAME, SO CHECK FOR SUITABLE LATENCY.  R START       7
C  TRUE IF THIS IS A DEMO GAME (VALUE IS IGNORED FOR RESTARTS).          START       8
                                                                         START       9
      IMPLICIT INTEGER(A-Z)                                              START      10
      LOGICAL PTIME,SOON,YESM,WIZARD                                     START      11
      DIMENSION HNAME(4)                                                 START      12
      COMMON   /WIZCOM/ WKDAY,WKEND,HOLID,HBEGIN,HEND,HNAME              START      13
      COMMON /WIZ2/ SHORT,MAGIC,MAGNM,LATNCY,SAVED,SAVET,SETUP           START      14
                                                                         START      15
C  FIRST FIND OUT WHETHER IT IS PRIME TIME (SAVE IN PTIME) AND, IF RESTA START      16
C  WHETHER IT*S TOO SOON (SAVE IN SOON).  PRIME-TIME SPECS ARE IN WKDAY, START      17
C  AND HOLID; SEE MAINT ROUTINE FOR DETAILS.  LATNCY IS REQUIRED DELAY B START      18
C  RESTARTING.  WIZARDS MAY CUT THIS TO A THIRD.                         START      19
                                                                         START      20
      CALL DATIME(D,T)                                                   START      21
      PRIMTM=WKDAY                                                       START      22
      IF(MOD(D,7).LE.1) PRIMTM=WKEND                                     START      23
      IF(D.GE.HBEGIN.AND.D.LE.HEND)PRIMTM=HOLID                          START      24
C MRR 2026      PTIME=((PRIMTM.AND.SHIFT(1,T/60)).NE.0) .AND. (MACHINE(MACH).EQ.0)
C  THIS IS DISABLED; WE NEVER CONSIDER IT PRIME TIME.
      PTIME = .FALSE.
      SOON=(.FALSE.)                                                     START      26
      IF(SETUP.GE.0)GOTO 20                                              START      27
      DELAY=(D-SAVED)*1440+(T-SAVET)                                     START      28
      IF(DELAY.GE.LATNCY)GOTO 20                                         START      29
      PRINT 10,DELAY                                                     START      30
10    FORMAT(1H ,* THIS ADVENTURE WAS SUSPENDED A MERE *,I3,             START      31
     + " MINUTES AGO.  ")
      SOON=.TRUE.                                                        START      33
      IF(DELAY.GE.LATNCY/3)GOTO 20                                       START      34
      CALL MSPEAK(2)                                                     START      35
      STOP                                                               START      36
                                                                         START      37
C  IF NEITHER TOO SOON NOR PRIME TIME, NO PROBLEM.  ELSE SPECIFY WHAT*S  START      38
                                                                         START      39
20    START=(.FALSE.)                                                    START      40
      IF(SOON)GOTO 30                                                    START      41
      IF(PTIME)GOTO 25                                                   START      42
22    SAVED=-1                                                           START      43
      RETURN                                                             START      44
                                                                         START      45
C  COME HERE IF NOT RESTARTING TOO SOON (MAYBE NOT RESTARTING AT ALL), B START      46
C  PRIME TIME.  GIVE OUR HOURS AND SEE IF HE*S A WIZARD.  IF NOT, THEN C START      47
C  RESTART, BUT IF JUST BEGINNING THEN WE CAN OFFER A SHORT GAME.        START      48
                                                                         START      49
25    CALL MSPEAK(3)                                                     START      50
      CALL HOURS                                                         START      51
      CALL MSPEAK(4)                                                     START      52
      IF(WIZARD(0))GOTO 22                                               START      53
      IF(SETUP.LT.0)GOTO 33                                              START      54
      START=YESM(5,7,7)                                                  START      55
      IF(START)GOTO 22                                                   START      56
      STOP                                                               START      57
                                                                         START      58
C  COME HERE IF RESTARTING TOO SOON.  IF HE*S A WIZARD, LET HIM GO (AND  START      59
C  THAT IT THEN DOESN*T MATTER WHETHER IT*S PRIME TIME).  ELSE, TOUGH BE START      60
                                                                         START      61
30    CALL MSPEAK(8)                                                     START      62
      IF(WIZARD(0))GOTO 22                                               START      63
33    CALL MSPEAK(9)                                                     START      64
      STOP                                                               START      65
      END                                                                START      66
                                                                         START      67
                                                                         START      68
                                                                         START      69
      SUBROUTINE MAINT                                                   MAINT       2
                                                                         MAINT       3
C  SOMEONE SAID THE MAGIC WORD TO INVOKE MAINTENANCE MODE.  MAKE SURE HE MAINT       4
C  WIZARD.  IF SO, LET HIM TWEAK ALL SORTS OF RANDOM THINGS, THEN EXIT S MAINT       5
C  SAVE TWEAKED VERSION.  SINCE MAGIC WORD MUST BE FIRST COMMAND GIVEN,  MAINT       6
C  THING WHICH NEEDS TO BE FIXED UP IS ABB(1).                           MAINT       7
                                                                         MAINT       8
      IMPLICIT INTEGER(A-Z)                                              MAINT       9
      LOGICAL YESM,WIZARD,BLKLIN                                         MAINT      10
      DIMENSION HNAME(4),ABB(150)                                        MAINT      11
      COMMON   /BLKCOM/ BLKLIN                                           MAINT      12
      COMMON   /ABBCOM/ ABB                                              MAINT      13
      COMMON   /WIZCOM/ WKDAY,WKEND,HOLID,HBEGIN,HEND,HNAME              MAINT      14
      COMMON /WIZ2/ SHORT,MAGIC,MAGNM,LATNCY,SAVED,SAVET,SETUP           MAINT      15
                                                                         MAINT      16
      IF(.NOT.WIZARD(0))RETURN                                           MAINT      17
      BLKLIN=(.FALSE.)                                                   MAINT      18
      IF(YESM(10,0,0))CALL HOURS                                         MAINT      19
      IF(YESM(11,0,0))CALL NEWHRS                                        MAINT      20
      IF(.NOT.YESM(26,0,0))GOTO 10                                       MAINT      21
      CALL MSPEAK(27)                                                    MAINT      22
      READ 1,HBEGIN                                                      MAINT      23
1     FORMAT(1I10)                                                       MAINT      24
      CALL MSPEAK(28)                                                    MAINT      25
      READ 1,HEND                                                        MAINT      26
      CALL DATIME(D,T)                                                   MAINT      27
      HBEGIN=HBEGIN+D                                                    MAINT      28
      HEND=HBEGIN+HEND-1                                                 MAINT      29
      CALL MSPEAK(29)                                                    MAINT      30
      READ 2,HNAME                                                       MAINT      31
2     FORMAT(4A5)                                                        MAINT      32
10    PRINT 12,SHORT                                                     MAINT      33
12    FORMAT(* LENGTH OF SHORT GAME (NULL TO LEAVE AT*,I3,*):*)          MAINT      34
      READ 1,X                                                           MAINT      35
      IF(X.GT.0)SHORT=X                                                  MAINT      36
      CALL MSPEAK(12)                                                    MAINT      37
      CALL GETIN(X,Y,Y,Y)                                                MAINT      38
      IF(X.NE.1H )MAGIC=X                                                MAINT      39
      CALL MSPEAK(13)                                                    MAINT      40
      READ 1,X                                                           MAINT      41
      IF(X.GT.0)MAGNM=X                                                  MAINT      42
      PRINT 16,LATNCY                                                    MAINT      43
16    FORMAT(* LATENCY FOR RESTART (NULL TO LEAVE AT*,I3,*):*)           MAINT      44
      READ 1,X                                                           MAINT      45
      IF(X.GT.0.AND.X.LT.45)CALL MSPEAK(30)                              MAINT      46
      IF(X.GT.0)LATNCY=MAX0(45,X)                                        MAINT      47
      IF(YESM(14,0,0))CALL MOTD(.TRUE.)                                  MAINT      48
      SAVED=0                                                            MAINT      49
      SETUP=2                                                            MAINT      50
      ABB(1)=0                                                           MAINT      51
      CALL MSPEAK(15)                                                    MAINT      52
      BLKLIN=.TRUE.                                                      MAINT      53
      CALL CIAO                                                          MAINT      54
      END                                                                MAINT      55
                                                                         MAINT      56
                                                                         MAINT      57
                                                                         MAINT      58
      LOGICAL FUNCTION WIZARD(DUMMY)                                     WIZARD      2
                                                                         WIZARD      3
C  ASK IF HE*S A WIZARD.  IF HE SAYS YES, MAKE HIM PROVE IT.  RETURN TRU WIZARD      4
C  REALLY IS A WIZARD.                                                   WIZARD      5
                                                                         WIZARD      6
      IMPLICIT INTEGER(A-Z)                                              WIZARD      7
      LOGICAL YESM                                                       WIZARD      8
      DIMENSION HNAME(4),VAL(5)                                          WIZARD      9
      COMMON   /WIZCOM/ WKDAY,WKEND,HOLID,HBEGIN,HEND,HNAME              WIZARD     10
      COMMON /WIZ2/ SHORT,MAGIC,MAGNM,LATNCY,SAVED,SAVET,SETUP           WIZARD     11
      WIZARD=YESM(16,0,7)                                                WIZARD     12
      IF(.NOT.WIZARD)RETURN                                              WIZARD     13
                                                                         WIZARD     14
C  HE SAYS HE IS.  FIRST STEP: DOES HE KNOW ANYTHING MAGICAL?            WIZARD     15
                                                                         WIZARD     16
      CALL MSPEAK(17)                                                    WIZARD     17
      CALL GETIN(WORD,X,Y,Z)                                             WIZARD     18
      IF(WORD.NE.MAGIC)GOTO 99                                           WIZARD     19
      GO TO 88
                                                                         WIZARD     20
C  HE DOES.  GIVE HIM A RANDOM CHALLENGE AND CHECK HIS REPLY.            WIZARD     21
                                                                         WIZARD     22
      CALL DATIME(D,T)                                                   WIZARD     23
      T=T*2+1                                                            WIZARD     24
      WORD=5H@@@@@                                                       WIZARD     25
      DO 15 Y=1,5                                                        WIZARD     26
      X=79+MOD(D,5)                                                      WIZARD     27
      D=D/5                                                              WIZARD     28
      DO 12 Z=1,X                                                        WIZARD     29
12    T=MOD(T*1027,1048576)                                              WIZARD     30
      VAL(Y)=(T*26)/1048576+1                                            WIZARD     31
15    WORD=WORD+SHIFT(VAL(Y),36-7*Y)                                     WIZARD     32
      IF(YESM(18,0,0))GOTO 99                                            WIZARD     33
      PRINT 18,WORD                                                      WIZARD     34
18    FORMAT(/1X,A5)                                                     WIZARD     35
      CALL GETIN(WORD,X,Y,Z)                                             WIZARD     36
      CALL DATIME(D,T)                                                   WIZARD     37
      T=(T/60)*40+(T/10)*10                                              WIZARD     38
      D=MAGNM                                                            WIZARD     39
      DO 19 Y=1,5                                                        WIZARD     40
      Z=MOD(Y,5)+1                                                       WIZARD     41
      X=MOD(IABS(VAL(Y)-VAL(Z))*MOD(D,10)+MOD(T,10),26)+1                WIZARD     42
      T=T/10                                                             WIZARD     43
      D=D/10                                                             WIZARD     44
19    WORD=WORD-SHIFT(X,36-7*Y)                                          WIZARD     45
      IF(WORD.NE.5H@@@@@)GOTO 99                                         WIZARD     46
                                                                         WIZARD     47
C  BY GEORGE, HE REALLY *IS* A WIZARD!
                                                                         WIZARD     49
88    CONTINUE
      CALL MSPEAK(19)                                                    WIZARD     50
      RETURN                                                             WIZARD     51
                                                                         WIZARD     52
C  AHA!  AN IMPOSTOR!
                                                                         WIZARD     54
99    CALL MSPEAK(20)                                                    WIZARD     55
      WIZARD=(.FALSE.)                                                   WIZARD     56
      RETURN                                                             WIZARD     57
      END                                                                WIZARD     58
                                                                         WIZARD     59
                                                                         WIZARD     60
                                                                         WIZARD     61
      SUBROUTINE HOURS                                                   HOURS       2
                                                                         HOURS       3
C  ANNOUNCE THE CURRENT HOURS WHEN THE CAVE IS OPEN FOR ADVENTURING.  TH HOURS       4
C  IS STORED IN WKDAY, WKEND, AND HOLID, WHERE BIT SHIFT(1,N) IS ON IFF  HOURS       5
C  HOUR FROM N:00 TO N:59 IS "PRIME TIME" (CAVE CLOSED).  WKDAY IS FOR   HOURS       6
C  WEEKDAYS, WKEND FOR WEEKENDS, HOLID FOR HOLIDAYS.  NEXT HOLIDAY IS FR HOURS       7
C  HBEGIN TO HEND.                                                       HOURS       8
                                                                         HOURS       9
      IMPLICIT INTEGER(A-Z)                                              HOURS      10
      DIMENSION HNAME(4),VAL(5)                                          HOURS      11
      COMMON   /WIZCOM/ WKDAY,WKEND,HOLID,HBEGIN,HEND,HNAME              HOURS      12
                                                                         HOURS      13
      PRINT 1                                                            HOURS      14
1     FORMAT()                                                           HOURS      15
      CALL HOURSX(WKDAY,5HMON -,5H FRI:)                                 HOURS      16
      CALL HOURSX(WKEND,5HSAT -,5H SUN:)                                 HOURS      17
      CALL HOURSX(HOLID,5HHOLID,5HAYS: )                                 HOURS      18
      CALL DATIME(D,T)                                                   HOURS      19
      IF(HEND.LT.D.OR.HEND.LT.HBEGIN)RETURN                              HOURS      20
      IF(HBEGIN.GT.D)GOTO 10                                             HOURS      21
      PRINT 5,HNAME                                                      HOURS      22
5     FORMAT(/* TODAY IS A HOLIDAY, NAMELY *,4A5)                        HOURS      23
      RETURN                                                             HOURS      24
                                                                         HOURS      25
10    D=HBEGIN-D                                                         HOURS      26
      T=5HDAYS,                                                          HOURS      27
      IF(D.EQ.1)T=5HDAY,                                                 HOURS      28
      PRINT 15,D,T,HNAME                                                 HOURS      29
15    FORMAT(/* THE NEXT HOLIDAY WILL BE IN*,I3,1H ,A5,* NAMELY *,4A5)   HOURS      30
      RETURN                                                             HOURS      31
      END                                                                HOURS      32
                                                                         HOURS      33
                                                                         HOURS      34
                                                                         HOURS      35
      SUBROUTINE HOURSX(H,DAY1,DAY2)                                     HOURSX      2
                                                                         HOURSX      3
C  USED BY HOURS (ABOVE) TO PRINT HOURS FOR EITHER WEEKDAYS OR WEEKENDS. HOURSX      4
                                                                         HOURSX      5
      IMPLICIT INTEGER(A-Z)                                              HOURSX      6
      LOGICAL FIRST                                                      HOURSX      7
                                                                         HOURSX      8
      FIRST=.TRUE.                                                       HOURSX      9
      FROM=-1                                                            HOURSX     10
      IF(H.NE.0)GOTO 10                                                  HOURSX     11
      PRINT 2,DAY1,DAY2                                                  HOURSX     12
2     FORMAT(10X,2A5,*  OPEN ALL DAY*)                                   HOURSX     13
      RETURN                                                             HOURSX     14
                                                                         HOURSX     15
10    FROM=FROM+1                                                        HOURSX     16
      IF((H.AND.SHIFT(1,FROM)).NE.0)GOTO 10                              HOURSX     17
      IF(FROM.GE.24)GOTO 20                                              HOURSX     18
      TILL=FROM                                                          HOURSX     19
14    TILL=TILL+1                                                        HOURSX     20
      IF((H.AND.SHIFT(1,TILL)).EQ.0.AND.TILL.NE.24)GOTO 14               HOURSX     21
      IF(FIRST)PRINT 16,DAY1,DAY2,FROM,TILL                              HOURSX     22
      IF(.NOT.FIRST)PRINT 18,FROM,TILL                                   HOURSX     23
16    FORMAT(10X,2A5,I4,*:00 TO*,I3,*:00*)                               HOURSX     24
18    FORMAT(20X,I4,*:00 TO*,I3,*:00*)                                   HOURSX     25
      FIRST=(.FALSE.)                                                    HOURSX     26
      FROM=TILL                                                          HOURSX     27
      GOTO 10                                                            HOURSX     28
                                                                         HOURSX     29
20    IF(FIRST)PRINT 22,DAY1,DAY2                                        HOURSX     30
22    FORMAT(10X,2A5,*  CLOSED ALL DAY*)                                 HOURSX     31
      RETURN                                                             HOURSX     32
      END                                                                HOURSX     33
                                                                         HOURSX     34
                                                                         HOURSX     35
                                                                         HOURSX     36
      SUBROUTINE NEWHRS                                                  NEWHRS      2
                                                                         NEWHRS      3
C  SET UP NEW HOURS FOR THE CAVE.  SPECIFIED AS INVERSE--I.E., WHEN IS I NEWHRS      4
C  CLOSED DUE TO PRIME TIME?  SEE HOURS (ABOVE) FOR DESC OF VARIABLES.   NEWHRS      5
                                                                         NEWHRS      6
      IMPLICIT INTEGER(A-Z)                                              NEWHRS      7
      DIMENSION HNAME(4)                                                 NEWHRS      8
      COMMON   /WIZCOM/ WKDAY,WKEND,HOLID,HBEGIN,HEND,HNAME              NEWHRS      9
                                                                         NEWHRS     10
      CALL MSPEAK(21)                                                    NEWHRS     11
      WKDAY=NEWHRX(5HWEEKD,4HAYS:)                                       NEWHRS     12
      WKEND=NEWHRX(5HWEEKE,4HNDS:)                                       NEWHRS     13
      HOLID=NEWHRX(5HHOLID,4HAYS:)                                       NEWHRS     14
      CALL MSPEAK(22)                                                    NEWHRS     15
      CALL HOURS                                                         NEWHRS     16
      RETURN                                                             NEWHRS     17
      END                                                                NEWHRS     18
                                                                         NEWHRS     19
                                                                         NEWHRS     20
                                                                         NEWHRS     21
      INTEGER FUNCTION NEWHRX(DAY1,DAY2)                                 NEWHRX      2
                                                                         NEWHRX      3
C  INPUT PRIME TIME SPECS AND SET UP A WORD OF INTERNAL FORMAT.          NEWHRX      4
                                                                         NEWHRX      5
      IMPLICIT INTEGER(A-Z)                                              NEWHRX      6
                                                                         NEWHRX      7
      NEWHRX=0                                                           NEWHRX      8
      PRINT 1,DAY1,DAY2                                                  NEWHRX      9
1     FORMAT(* PRIME TIME ON *,2A5)                                      NEWHRX     10
10    PRINT 2                                                            NEWHRX     11
2     FORMAT(* FROM:*)                                                   NEWHRX     12
      READ 3,FROM                                                        NEWHRX     13
3     FORMAT(1I10)                                                       NEWHRX     14
      IF(FROM.LT.0.OR.FROM.GE.24)RETURN                                  NEWHRX     15
      PRINT 4                                                            NEWHRX     16
4     FORMAT(* TILL:*)                                                   NEWHRX     17
      READ 3,TILL                                                        NEWHRX     18
      TILL=TILL-1                                                        NEWHRX     19
      IF(TILL.LT.FROM.OR.TILL.GE.24)RETURN                               NEWHRX     20
      DO 5 I=FROM,TILL                                                   NEWHRX     21
5     NEWHRX=(NEWHRX.OR.SHIFT(1,I))                                      NEWHRX     22
      GOTO 10                                                            NEWHRX     23
      END                                                                NEWHRX     24
                                                                         NEWHRX     25
                                                                         NEWHRX     26
                                                                         NEWHRX     27
      SUBROUTINE MOTD(ALTER)                                             MOTD        2
                                                                         MOTD        3
C  HANDLES MESSAGE OF THE DAY.  IF ALTER IS TRUE, READ A NEW MESSAGE FRO MOTD        4
C  WIZARD.  ELSE PRINT THE CURRENT ONE.  MESSAGE IS INITIALLY NULL.      MOTD        5
                                                                         MOTD        6
      IMPLICIT INTEGER(A-Z)                                              MOTD        7
      LOGICAL ALTER                                                      MOTD        8
      DIMENSION MSG(100)                                                 MOTD        9
      DATA MSG/100*-1/                                                   MOTD       10
                                                                         MOTD       11
      IF(ALTER)GOTO 50                                                   MOTD       12
                                                                         MOTD       13
      K=1                                                                MOTD       14
10    IF(MSG(K).LT.0)RETURN                                              MOTD       15
      G=K+1                                                              MOTD       16
      G1=MSG(K)-1                                                        MOTD       17
      PRINT 20,(MSG(I),I=G,G1)                                           MOTD       18
20    FORMAT(1H ,14A5)                                                   MOTD       19
      K=MSG(K)                                                           MOTD       20
      GOTO 10                                                            MOTD       21
                                                                         MOTD       22
50    M=1                                                                MOTD       23
      CALL MSPEAK(23)                                                    MOTD       24
55    G=M+1
      G1=M+14                                                            MOTD       26
      PRINT 20
      READ 56,(MSG(I),I=G,G1),K
56    FORMAT(15A5)                                                       MOTD       28
      IF(K.EQ.1H )GOTO 60                                                MOTD       29
      CALL MSPEAK(24)                                                    MOTD       30
      GOTO 55                                                            MOTD       31
60    DO 62 I=1,14                                                       MOTD       32
      K=M+15-I                                                           MOTD       33
      IF(MSG(K).NE.1H )GOTO 65                                           MOTD       34
62    CONTINUE                                                           MOTD       35
      GOTO 90                                                            MOTD       36
65    MSG(M) = K+1
      M=K+1
      IF(M+14.LT.100)GOTO 55                                             MOTD       39
      CALL MSPEAK(25)                                                    MOTD       40
90    MSG(M)=-1                                                          MOTD       41
      RETURN                                                             MOTD       42
      END                                                                MOTD       43
                                                                         MOTD       44
                                                                         MOTD       45
                                                                         MOTD       46
      SUBROUTINE POOF                                                    POOF        2
                                                                         POOF        3
C  AS PART OF DATABASE INITIALISATION, WE CALL POOF TO SET UP SOME DUMMY POOF        4
C  PRIME-TIME SPECS, MAGIC WORDS, ETC.                                   POOF        5
                                                                         POOF        6
      IMPLICIT INTEGER(A-Z)                                              POOF        7
      DIMENSION HNAME(4)                                                 POOF        8
      COMMON   /WIZCOM/ WKDAY,WKEND,HOLID,HBEGIN,HEND,HNAME              POOF        9
      COMMON /WIZ2/ SHORT,MAGIC,MAGNM,LATNCY,SAVED,SAVET,SETUP           POOF       10
                                                                         POOF       11
      WKDAY=00777400B
      WKEND=0
      HOLID=0                                                            POOF       14
      HBEGIN=0                                                           POOF       15
      HEND=-1                                                            POOF       16
      SHORT=30                                                           POOF       17
      MAGIC=5HDWARF                                                      POOF       18
      MAGNM=11111                                                        POOF       19
      LATNCY=2
      RETURN                                                             POOF       21
      END                                                                POOF       22
      INTEGER FUNCTION SHIFT(VAL,DIST)                                   SHIFT       2
                                                                         SHIFT       3
      IMPLICIT INTEGER(A-Z)                                              SHIFT       4
                                                                         SHIFT       5
C  RETURN VAL LEFT-SHIFTED (LOGICALLY) DIST BITS (RIGHT-SHIFT IF DIST<0) SHIFT       6
                                                                         SHIFT       7
      SHIFT=VAL                                                          SHIFT       8
      IF(DIST)10,20,30                                                   SHIFT       9
10    IDIST=-DIST                                                        SHIFT      10
      DO 11 I=1,IDIST                                                    SHIFT      11
      J=0                                                                SHIFT      12
      IF(SHIFT.LT.0)J=200000000000B                                      SHIFT      13
11    SHIFT=((SHIFT.AND.377777777777B)/2)+J                              SHIFT      14
20    RETURN                                                             SHIFT      15
30    DO 31 I=1,DIST                                                     SHIFT      16
      J=0                                                                SHIFT      17
      IF((SHIFT.AND.200000000000B).NE.0)J=400000000000B                  SHIFT      18
31    SHIFT=(SHIFT.AND.177777777777B)*2+J                                SHIFT      19
      RETURN                                                             SHIFT      20
      END                                                                SHIFT      21
                                                                         SHIFT      22
                                                                         SHIFT      23
                                                                         SHIFT      24
      INTEGER FUNCTION RAN(RANGE)                                        RAN         2
                                                                         RAN         3
C  SINCE THE RAN FUNCTION IN LIB40 SEEMS TO BE A REAL LOSE, WE*LL USE ON RAN         4
C  OUR OWN.  IT*S BEEN RUN THROUGH MANY OF THE TESTS IN KNUTH VOL. 2 AND RAN         5
C  SEEMS TO BE QUITE RELIABLE.  RAN RETURNS A VALUE UNIFORMLY SELECTED   RAN         6
C  BETWEEN 0 AND RANGE-1.  NOTE RESEMBLANCE TO ALG USED IN WIZARD.       RAN         7
                                                                         RAN         8
      IMPLICIT INTEGER(A-Z)                                              RAN         9
      DATA R/0/                                                          RAN        10
                                                                         RAN        11
      D=1                                                                RAN        12
      IF(R.NE.0)GOTO 1                                                   RAN        13
      CALL DATIME(D,T)                                                   RAN        14
      R=18*T+5                                                           RAN        15
      D=1000+MOD(D,1000)                                                 RAN        16
1     DO 2 T=1,D                                                         RAN        17
2     R=MOD(R*1021,1048576)                                              RAN        18
      RAN=(RANGE*R)/1048576                                              RAN        19
      RETURN                                                             RAN        20
      END                                                                RAN        21
                                                                         RAN        22
                                                                         RAN        23
                                                                         RAN        24
      SUBROUTINE DATIME(D,T)                                             DATIME      2
                                                                         DATIME      3
C  RETURN THE DATE AND TIME IN D AND T.  D IS NUMBER OF DAYS SINCE 01-JA DATIME      4
C  T IS MINUTES PAST MIDNIGHT.  THIS IS HARDER THAN IT SOUNDS, BECAUSE T DATIME      5
C  FINAGLED DEC FUNCTIONS RETURN THE VALUES ONLY AS ASCII STRINGS!
                                                                         DATIME      7
      IMPLICIT INTEGER(A-Z)                                              DATIME      8
      IBITS(IWORD,ILARGE,ISMALL) = SHIFT(IWORD,-ISMALL) .AND.
     + SHIFT(MASK(ILARGE-ISMALL+1),ILARGE-ISMALL+1)
      
      CALL JDATE(JD)
      YEAR = 10*(IBITS(JD,29,24)-1R0)+(IBITS(JD,23,18)-1R0)
      YEAR = YEAR - 77
      DAYS = 100*(IBITS(JD,17,12)-1R0)+10*(IBITS(JD,11,6)-1R0) +
     +       (IBITS(JD,5,0)-1R0)
      D = YEAR*365 + YEAR/4 + DAYS - 1
      
      CALL TIME(TIM)
      HOURS = 10*(IBITS(TIM,53,48)-1R0)+(IBITS(TIM,47,42)-1R0)
      MIN = 10*(IBITS(TIM,35,30)-1R0)+(IBITS(TIM,29,24)-1R0)
      T = 60*HOURS + MIN
      RETURN                                                             DATIME     35
      END                                                                DATIME     36
                                                                         DATIME     37
                                                                         DATIME     38
                                                                         DATIME     39
      SUBROUTINE CIAO                                                    CIAO        2
                                                                         CIAO        3
C  EXITS, AFTER ISSUING REMINDER TO SAVE NEW CORE IMAGE.  USED WHEN SUSP CIAO        4
C  AND WHEN CREATING NEW VERSION VIA MAGIC MODE.  ON SOME SYSTEMS, THE C CIAO        5
C  IMAGE IS LOST ONCE THE PROGRAM EXITS.  IF SO, SET K=31 INSTEAD OF 32. CIAO        6
                                                                         CIAO        7
      IMPLICIT INTEGER(A-Z)                                              CIAO        8
      DATA K/33/
                                                                         CIAO       10
      CALL MSPEAK(K)                                                     CIAO       11
      IF(K.EQ.31)CALL GETIN(A,B,C,D)                                     CIAO       12
      CALL CHECKPT
      RETURN
      END                                                                CIAO       14
                                                                         CIAO       15
                                                                         CIAO       16
                                                                         CIAO       17
      SUBROUTINE BUG(NUM)                                                BUG         2
      IMPLICIT INTEGER(A-Z)                                              BUG         3
                                                                         BUG         4
C  THE FOLLOWING CONDITIONS ARE CURRENTLY CONSIDERED FATAL BUGS.  NUMBER BUG         5
C  ARE DETECTED WHILE READING THE DATABASE; THE OTHERS OCCUR AT "RUN TIM BUG         6
C       0       MESSAGE LINE > 70 CHARACTERS                             BUG         7
C       1       NULL LINE IN MESSAGE                                     BUG         8
C       2       TOO MANY WORDS OF MESSAGES                               BUG         9
C       3       TOO MANY TRAVEL OPTIONS                                  BUG        10
C       4       TOO MANY VOCABULARY WORDS                                BUG        11
C       5       REQUIRED VOCABULARY WORD NOT FOUND                       BUG        12
C       6       TOO MANY RTEXT OR MTEXT MESSAGES                         BUG        13
C       7       TOO MANY HINTS                                           BUG        14
C       8       LOCATION HAS COND BIT BEING SET TWICE                    BUG        15
C       9       INVALID SECTION NUMBER IN DATABASE                       BUG        16
C       20      SPECIAL TRAVEL (500>L>300) EXCEEDS GOTO LIST             BUG        17
C       21      RAN OFF END OF VOCABULARY TABLE                          BUG        18
C       22      VOCABULARY PRINT (N/1000) NOT BETWEEN 0 AND 3            BUG        19
C       23      INTRANSITIVE ACTION VERB EXCEEDS GOTO LIST               BUG        20
C       24      TRANSITIVE ACTION VERB EXCEEDS GOTO LIST                 BUG        21
C       25      CONDITIONAL TRAVEL ENTRY WITH NO ALTERNATIVE             BUG        22
C       26      LOCATION HAS NO TRAVEL ENTRIES                           BUG        23
C       27      HINT NUMBER EXCEEDS GOTO LIST                            BUG        24
C       28      INVALID MONTH RETURNED BY DATE FUNCTION                  BUG        25
                                                                         BUG        26
      PRINT 1, NUM                                                       BUG        27
1     FORMAT (1H ,* FATAL ERROR, SEE SOURCE CODE FOR INTERPRETATION.*/   BUG        28
     +* PROBABLY CAUSE: ERRONEOUS INFO IN DATABASE.*/                    BUG        29
     +* ERROR CODE =*,I2/)                                               BUG        30
      CALL NONFTL
      END                                                                BUG        32
*ADDFILE
*DECK GETIN1
      SUBROUTINE GETIN1(CHARS,INDEX,WORD,WORDX)
C
C   HELPER FOR 'GETIN'--RETURNS WORD AND WORDX AS THE FIRST 5
C   AND SECOND 5 CHARS OF THE CURRENT ENGLISH WORD IN 'CHARS',
C   WHICH IS A 40R1 ARRAY.  'INDEX' IS A POINTER TO 'CHARS'.
C   WORD = 0 IF INPUT ALL BLANKS.
C
      IMPLICIT INTEGER (A-Z)
      DIMENSION CHARS(40)
      DATA BLANK /1R /,TOPBLK/5L     /
      
      INSCHR(WORD,CHAR) = SHIFT(WORD,6) .OR. SHIFT(CHAR,30)
      
      DO 100 NCH = 1,4
         IF(CHARS(INDEX).NE.BLANK) GO TO 150
         INDEX = INDEX + 1
100      CONTINUE
      
C   INPUT IS ALL BLANKS (AS FAR AS I'M GOING TO TEST).
      
      WORD = 0
      GO TO 999
      
150   WORD = TOPBLK
      WORDX = TOPBLK
      DO 200 ICH = 1,5
         IF(CHARS(INDEX).EQ.BLANK) GO TO 280
            WORD = INSCHR(WORD,CHARS(INDEX))
            INDEX = INDEX + 1
200      CONTINUE
      
C   THERE MAY BE MORE CHARS THAN CAN FIT IN 'WORD'-
C   GO TO SECOND WORD, WORDX.
      
      DO 240 ICH3 = 1,5
         IF(CHARS(INDEX).EQ.BLANK) GO TO 260
            WORDX = INSCHR(WORDX,CHARS(INDEX))
            INDEX = INDEX + 1
240      CONTINUE
      
C   SKIP TO NEXT BLANK FOR NEXT CALL TO GETIN1, IF ANY
      
      DO 250 ICH4 = 1,40
250      IF(CHARS(INDEX).EQ.BLANK) GO TO 999
      CALL REMARK("INTERNAL ERROR IN GETIN1")
      
C   FILL OUT WORDX WITH BLANKS
      
260   DO 270 ICH5 = ICH3,5
270      WORDX = INSCHR(WORDX,BLANK)
      GO TO 999
      
C   FILL OUT REMAINDER OF 'WORD' WITH BLANKS
      
280   DO 300 ICH2 = ICH,5
         WORD = INSCHR(WORD,BLANK)
300      CONTINUE
      WORDX = TOPBLK
      
999   RETURN
      END
