{
module Parser
 
where 

import Lex
import Params

}
  
%name parser
%tokentype { PosToken }

%token 
    varNuminst       {(Numinst,      _, _)} 
    varNumclauses    {(Numclauses,   _, _)} 
    varList          {(Csize,        _, _)} 
    varMods          {(Mods,         _, _)} 
    varGdepth        {(Gdepth,       _, _)}
    varForce_depths  {(Force_depths, _, _)}
    varMdepth        {(Mdepth,       _, _)} 
    varAtdepth       {(Atdepth,      _, _)} 
    varDwdepth       {(Dwdepth,      _, _)} 
    varUmdepth       {(Umdepth,      _, _)} 
    varInvdepth      {(Invdepth,     _, _)} 
    varPvars         {(Pvars,        _, _)} 
    varNomvars       {(Nomvars,      _, _)} 
    varStvars        {(Stvars,       _, _)} 
    varPmod          {(Pmod,         _, _)} 
    varPat           {(Pat,          _, _)} 
    varPdown         {(Pdown,        _, _)} 
    varPuniv         {(Puniv,        _, _)} 
    varPinv          {(Pinv ,        _, _)} 
    varPprop         {(Pprop,        _, _)} 
    varPnom          {(Pnom,         _, _)} 
    varPsvar         {(Psvar,        _, _)} 
    varPneg          {(Pneg,         _, _)} 
    varPop           {(Pop,          _, _)} 
    varSavefile      {(Savefile,     _, _)}
    num              {(MyNum $$,     _, _)} 
    bool             {(MyBool $$,    _, _)}
    '='              {(Equality,     _, _)} 
    '['              {(OBr,          _, _)} 
    ']'              {(CBr,          _, _)} 
    ','              {(Comma,        _, _)} 

%%

Input : 
     {[]}
   | Var Input
     {$1:$2}

Var :
    varNuminst '=' num
    {(Numinst,$3)}
  | varNumclauses '=' num
    {(Numclauses,$3)}
  | varList '=' List
    {(Csize,$3)}
  | varMods '=' num
    {(Mods,$3)}
  | varGdepth '=' num
    {(Gdepth,$3)}
  | varForce_depths '=' bool
    {(Force_depths,$3)}
  | varMdepth '=' num
    {(Mdepth,$3)}
  | varAtdepth '=' num
    {(Atdepth,$3)}
  | varDwdepth '=' num
    {(Dwdepth,$3)}
  | varUmdepth '=' num
    {(Umdepth,$3)}
  | varInvdepth '=' num
    {(Invdepth,$3)}
  | varPvars '=' num
    {(Pvars,$3)}
  | varNomvars '=' num
    {(Nomvars,$3)}
  | varStvars '=' num
    {(Stvars,$3)}
  | varPmod '=' num
    {(Pmod,$3)}
  | varPat '=' num
    {(Pat,$3)}
  | varPdown '=' num
    {(Pdown,$3)}
  | varPuniv '=' num
    {(Puniv,$3)}
  | varPinv '=' num
    {(Pinv,$3)}
  | varPprop '=' num
    {(Pprop,$3)}
  | varPnom '=' num
    {(Pnom,$3)}
  | varPsvar '=' num
    {(Psvar,$3)}
  | varPneg '=' num
    {(Pneg,$3)}
  | varPop '=' num
    {(Pop,$3)}
  | varSavefile '=' bool
    {(Savefile,$3)}

List :
  '[' Seq ']'
  {"[" ++ ($2 ++ "]")}

Seq : 
  num 
  {$1}
 | Seq ',' num
  {$1 ++ ("," ++ $3)}  

{
happyError :: [PosToken] -> a
happyError ((t, l, c):cs) = 
    let {
	mess = if (l == 0) 
	       then "Parse error in arguments near col. " ++ show c
               else "Parse error in .hgenrc near line " ++ 
				   show l ++ 
				   ", col. " ++
				   show c
    } in 
    error (mess)
}
     






