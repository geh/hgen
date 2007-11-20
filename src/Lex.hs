module Lex

where

import Char

type PosToken = (Token, Int, Int)

data Token = 
    Numinst | Numclauses | Csize        | Mods     | Gdepth   | Force_depths | Mdepth | Atdepth | 
    Dwdepth | Umdepth    | Invdepth     | Pvars    | Nomvars  | Stvars       | Pmod   | 
    Pat     | Pdown      | Puniv        | Pinv     | Pprop    | Pnom         | Psvar  |
    Pneg    | Pop        | MyNum String | Equality | Savefile |OBr     | CBr          | Comma  | MyBool String
  deriving Show

lexer :: Int -> Int -> [Char] -> [PosToken]
lexer l c []
    = []
lexer l c ('n':'u':'m':'i':'n':'s':'t':cs)
    = (Numinst, l, c):lexer l (c+7) cs
lexer l c ('n':'u':'m':'c':'l':'a':'u':'s':'e':'s':cs)
    = (Numclauses, l, c):lexer l (c+11) cs
lexer l c ('c':'s':'i':'z':'e':cs)
    = (Csize, l, c):lexer l (c+5) cs
lexer l c ('m':'o':'d':'s':cs)
    = (Mods, l, c):lexer l (c+4) cs
lexer l c ('g':'d':'e':'p':'t':'h':cs)
    = (Gdepth, l, c):lexer l (c+6) cs
lexer l c ('f':'o':'r':'c':'e':'_':'d':'e':'p':'t':'h':'s':cs)
    = (Force_depths, l, c):lexer l (c+12) cs
lexer l c ('m':'d':'e':'p':'t':'h':cs)
    = (Mdepth, l, c):lexer l (c+6) cs
lexer l c ('a':'t':'d':'e':'p':'t':'h':cs)
    = (Atdepth, l, c):lexer l (c+7) cs
lexer l c ('d':'w':'d':'e':'p':'t':'h':cs)
    = (Dwdepth, l, c):lexer l (c+7) cs
lexer l c ('u':'m':'d':'e':'p':'t':'h':cs)
    = (Umdepth, l, c):lexer l (c+7) cs
lexer l c ('i':'n':'v':'d':'e':'p':'t':'h':cs)
    = (Invdepth, l, c):lexer l (c+8) cs
lexer l c ('p':'v':'a':'r':'s':cs)
    = (Pvars, l, c):lexer l (c+5) cs
lexer l c ('n':'o':'m':'v':'a':'r':'s':cs)
    = (Nomvars, l, c):lexer l (c+7) cs
lexer l c ('s':'t':'v':'a':'r':'s':cs)
    = (Stvars, l, c):lexer l (c+6) cs
lexer l c ('p':'m':'o':'d':cs)
    = (Pmod, l, c):lexer l (c+4) cs
lexer l c ('p':'a':'t':cs)
    = (Pat, l, c):lexer l (c+3) cs
lexer l c ('p':'d':'o':'w':'n':cs)
    = (Pdown, l, c):lexer l (c+5) cs
lexer l c ('p':'u':'n':'i':'v':cs)
    = (Puniv, l, c):lexer l (c+5) cs
lexer l c ('p':'i':'n':'v':cs)
    = (Pinv, l, c):lexer l (c+4) cs
lexer l c ('p':'p':'r':'o':'p':cs)
    = (Pprop, l, c):lexer l (c+5) cs
lexer l c ('p':'n':'o':'m':cs)
    = (Pnom, l, c):lexer l (c+4) cs
lexer l c ('p':'s':'v':'a':'r':cs)
    = (Psvar, l, c):lexer l (c+5) cs
lexer l c ('p':'n':'e':'g':cs)
    = (Pneg, l, c):lexer l (c+4) cs
lexer l c ('p':'o':'p':cs)
    = (Pop, l, c):lexer l (c+3) cs
lexer l c ('s':'a':'v':'e':'f':'i':'l':'e':cs)
    = (Savefile, l, c):lexer l (c+8) cs
lexer l c ('=':cs)
    = (Equality, l, c):lexer l (c+1) cs
lexer l c ('[':cs)
    = (OBr, l, c):lexer l (c+1) cs
lexer l c (']':cs)
    = (CBr, l, c):lexer l (c+1) cs
lexer l c (',':cs)
    = (Comma, l, c):lexer l (c+1) cs
lexer l c ('T':'r':'u':'e':cs)
      = (MyBool "True", l, c): lexer l (c+4) cs
lexer l c ('F':'a':'l':'s':'e':cs)
      = (MyBool "False", l, c): lexer l (c+5) cs

lexer l c (ch:cs) 
    | ((ch == '\r') || (ch == '\f') || (ch == '\v') || (ch == '\n')) = lexer (l+1) 1 cs
    | ((ch == ' ') || (ch == '\t')) = lexer l (c+1) cs
    | (ch == '%') = lexer (l+1) 0 (tail(dropWhile ( \x -> not(x == '\n')) cs))
    | otherwise = case span isDigit (ch:cs) of
		{
		 ([],rest) -> let {
				   mess = if (l == 0) 
				   then "Syntax error in arguments near col. " ++ show c
				   else "Syntax error in .hgenrc near line " ++ show l ++ ", col. " ++ show c
				  } in 
		 error (mess);
		 (num,rest) -> (MyNum num, l, c):lexer l (c+ (length num)) rest;
		}

