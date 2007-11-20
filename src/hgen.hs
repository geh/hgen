-- TODO : deep binding of downarrow
-- TODO : Maximum depth exceded (check arguments prob=0 => maxdepth=0)
-- TODO : Whe one operator reaches maximum depth we distribute its probability 
--        to the other operators.  Other possibility is to also increase the probability
--        of atoms.
-- TODO : We are not checking for repeated clauses. We may have to come up with a normal form 
--        that sorts the atoms, or maybe reuse the trie functions 

module Main (main)
 
where

--import System.Environment
import Debug.Trace(trace) 
import System(getArgs)
import Random(StdGen,randomR,newStdGen)
import Control.Monad.State(get,put,State,evalState)
--import System.Posix.Files(fileExist)
import System.Directory(doesFileExist)

import Lex
import Parser
import Params

data Formula 
    = Fprop Int
    | Fnom Int
    | Fvar Int 
    | Fnot  Formula
    | Fand  [Formula]
    | For  [Formula]
    | Fbox Int Formula
    | Fubox Formula
    | Fibox Int Formula
    | Fat Int Formula
    | Fatv Int Formula
    | Fdown Int Formula
   deriving Show

data Shape = 
    Shp Int [Shape] 
   deriving Show


myInit :: Params
myInit = Prms {numinst       = 1, -- Number of Instances to Generate.
               numclauses    = 5, -- Number of Clauses to Generate per Instance.
               csize         = [0,0,1], -- Size of a Clause. (ie [1,1,1] means same chance for length 1,2 or 3)
               mods          = 1, -- Number of Modalities.
               gdepth        = 6, -- Global (maximum) depth
               force_depths  = False, -- Force global max depth (ignore max depth per operator)
               mdepth        = 2, -- Modal Depth.
               atdepth       = 2, -- @ Depth.
               dwdepth       = 0, -- Downarrow Depth.
               umdepth       = 0, -- Universal Modality Depth.
               invdepth      = 0, -- Inverse Modality Depth.
               pvars         = 5, -- Number of prop vars.
               nomvars       = 5, -- Number of nominals.
               stvars        = 0, -- Number of state variables.
               pmod          = 1, -- Probability of a modal operator.
               pat           = 1, -- Probability of an @ operator 
               pdown         = 0, -- Probability of a downarrow operator
               puniv         = 0, -- Probability of an univ. modality
               pinv          = 0, -- Probability of an inv. modality
               pprop         = 1, -- Probability of a proposition
               pnom          = 1, -- Probability of a nominal
               psvar         = 0,  -- Probability of a state variable
               pneg          = 50, -- Probability of a negation
               pop           = 50,  -- Probability of an operator
               savefile      = False -- Whether to save a configuration file
 } 


-- probsOp : Given the set of parameters (which varies as the formula grows) 
-- it returns the probability of appearance for every operator
--  Downarrow requires another operator as argument: if we run out, no downarrow. 
--  This can cause downarrow depth problems!
probsOp :: Params -> [Int]
probsOp p = 
      let dzero x = if (x==0) then 0 else 1
          in if (not (force_depths p))
              then [(dzero (mdepth p))   * (pmod p),
                    (dzero (atdepth p))  * (pat p),
                    (dzero (dwdepth p))  * (pdown p),
                    (dzero (umdepth p))  * (puniv p),
                    (dzero (invdepth p)) * (pinv p)]
              else [pmod p, pat p, pdown p, puniv p, pinv p]

-- probsProp : Given the set of parameters (which varies as the
-- formula grows) and a list of atoms, it returns the probability of an
-- atom of being of each type, the probability being zero if all the
-- possible different atoms of that type are already present on the list

probsProp :: Params -> [Formula] -> [Int] -> [Int]
probsProp p flist vlist = 
    let { dzero x = if (x<=0) then 0 else 1;
          stillPs = dzero ((pvars p)   -(sum (map hmpro flist)));
          stillNs = dzero ((nomvars p) -(sum (map hmnom flist)));
          stillVs = dzero ((length vlist)  -(sum (map isVar flist)));
        } in [ (pprop p)*stillPs, (pnom p)*stillNs, (psvar p)*stillVs]

main :: IO ()

main = do {
        conf <- getConf myInit;
        args <- getArgs;
        x1 <- newStdGen;
        let conf' = treatArgs conf args
            fname = "hcnf"++
                  "C" ++(show (numclauses conf')) ++ "-" ++
                  "S" ++(show (csize conf')) ++ "-" ++
                  "M" ++(show (mods conf')) ++ "-" ++
                  "GD"++(show (gdepth conf')) ++ "-" ++
--          "@D"++(show (atdepth  conf')) ++ "-" ++
--          "DD"++(show (dwdepth  conf')) ++ "-" ++
--          "UD"++(show (umdepth  conf')) ++ "-" ++
--          "ID"++(show (invdepth conf')) ++ "-" ++
                  "NP"++(show (pvars conf')) ++ "-" ++
                  "NN"++(show (nomvars conf')) ++ "-" ++
                  "NS"++(show (stvars conf'))
            frmlist = evalState (generateFormulaList (numinst conf') conf') x1
        in do {
            putStr "Setting the following parameters:\n";
            putStr (show conf');
            if (savefile conf') 
            then do
                  putStr "Writing parameters to file .hgenrc!\n";
                  writeFile ".hgenrc" (defaultParams conf');
                  writeList fname (numinst conf') frmlist
            else 
                  writeList fname (numinst conf') frmlist
            }
        }
       

defineParams :: Params -> [(Token,String)] -> Params
defineParams p [] = p
defineParams p ((f,v):s) = 
    case f of {
               Numinst      -> defineParams p{numinst = (read v)} s;
               Numclauses   -> defineParams p{numclauses = (read v)} s; 
               Csize        -> defineParams p{csize = (read v)} s;       
               Mods         -> defineParams p{mods = (read v)} s;        
               Gdepth       -> defineParams p{gdepth = (read v)} s;
               Force_depths -> defineParams p{force_depths = (read v)} s;      
               Mdepth       -> defineParams p{mdepth = (read v)} s;      
               Atdepth      -> defineParams p{atdepth = (read v)} s;     
               Dwdepth      -> defineParams p{dwdepth = (read v)} s;     
               Umdepth      -> defineParams p{umdepth = (read v)} s;     
               Invdepth     -> defineParams p{invdepth = (read v)} s;
               Pvars        -> defineParams p{pvars = (read v)} s;       
               Nomvars      -> defineParams p{nomvars = (read v)} s;     
               Stvars       -> defineParams p{stvars = (read v)} s;      
               Pmod         -> defineParams p{pmod = (read v)} s;        
               Pat          -> defineParams p{pat = (read v)} s;         
               Pdown        -> defineParams p{pdown = (read v)} s;       
               Puniv        -> defineParams p{puniv = (read v)} s;   
               Pinv         -> defineParams p{pinv = (read v)} s;    
               Pprop        -> defineParams p{pprop = (read v)} s;       
               Pnom         -> defineParams p{pnom = (read v)} s;       
               Psvar        -> defineParams p{psvar = (read v)} s;       
               Pneg         -> defineParams p{pneg = (read v)} s;        
               Pop          -> defineParams p{pop = (read v)} s;         
               Savefile     -> defineParams p{savefile = (read v)} s
          }

treatArgs :: Params -> [String] -> Params
treatArgs p s = {-let { p' = defineParams p (parser (lexer 0 0 (unwords s)));
                      sumprobs    = (pmod p)+(pat p)+(pdown p)+(puniv p)+(pinv p);
                      newmdepth   = (gdepth p) * (pmod p)  `div` sumprobs;
                      newatdepth  = (gdepth p) * (pat p)   `div` sumprobs;
                      newdwdepth  = (gdepth p) * (pdown p) `div` sumprobs;
                      newumdepth  = (gdepth p) * (puniv p) `div` sumprobs;
                      newinvdepth = (gdepth p) * (pinv p)  `div` sumprobs;
                    }
        in p'{mdepth  = newmdepth, 
              atdepth = newatdepth, 
              dwdepth = newdwdepth, 
              umdepth = newumdepth,
              invdepth= newinvdepth}-}
              defineParams p (parser (lexer 0 0 (unwords s)))

defaultParams :: Params -> String
defaultParams p = " numinst = " ++ show (numinst p) ++ 
      "\t\t% Number of Instances to Generate.\n numclauses = " ++ 
      show (numclauses p) ++ 
      "\t\t% Number of Clauses to generate per Instance. \n csize = " ++ 
      show (csize p) ++ 
      "\t% Size of a Clause. (ie [1,1,1] means same chance for length 1, 2 or 3).\n mods = " ++ 
      show (mods p) ++ 
      "\t\t% Number of Modalities.\n gdepth = " ++ 
      show (gdepth p) ++ 
      "\t\t% Global (max) Depth.\n force_depths = " ++ 
      show (force_depths p) ++ 
      "\t% Force depth per operator.\n mdepth = " ++ 
      show (mdepth p) ++ 
      "\t\t% Modal Depth.\n atdepth = " ++ 
      show (atdepth p) ++ 
      "\t\t% @ Depth.\n dwdepth = " ++ 
      show (dwdepth p) ++ 
      "\t\t% Downarrow Depth.\n umdepth = " ++ 
      show (umdepth p) ++ 
      "\t\t% Universal Modality Depth.\n invdepth = " ++ 
      show (invdepth p) ++ 
      "\t\t% Inverse Modality Depth.\n pvars = " ++ 
      show (pvars p) ++ 
      "\t\t% Number of propositional varsiables.\n nomvars = " ++ 
      show (nomvars p) ++ 
      "\t\t% Number of nominals.\n stvars = " ++ 
      show (stvars p) ++ 
      "\t\t% Number of state variables.\n pmod = " ++ 
      show (pmod p) ++ 
      "\t\t% (Relative) Probability of a modal operator.\n pat = " ++ 
      show (pat p) ++ 
      "\t\t% (Relative) Probability of an @ operator.\n pdown = " ++ 
      show (pdown p) ++ 
      "\t\t% (Relative) Probability of a downarrow operator.\n puniv = " ++ 
      show (puniv p) ++ 
      "\t\t% (Relative) Probability of an universal modality.\n pinv = " 
      ++ show (pinv p) ++ 
      "\t\t% (Relative) Probability of an inverse modality.\n pprop = " ++ 
      show (pprop p) ++ 
      "\t\t% (Relative) Probability of a propositional variable.\n pnom = " ++ 
      show (pnom p) ++ 
      "\t\t% (Relative) Probability of a nominal.\n psvar = " ++ 
      show (psvar p) ++ 
      "\t\t% (Relative) Probability of a state variable.\n pneg = " ++ 
      show (pneg p) ++ 
      "\t\t% (Absolute) Probability of a negation.\n pop = " ++ 
      show (pop p) ++ 
      "\t\t% (Absolute) Probability of an operator.\n"

getConf :: Params -> IO Params

getConf p = do
    test <- doesFileExist ".hgenrc"
    if (test) 
      then do
            putStr "File .hgenrc exists.\nReading initial parameters from there.\n";
            fconf <- readFile ".hgenrc"
            return (defineParams p (parser (lexer 1 1 fconf)))
      else return p


{- choose: Given 
     
   - a list of natural numbers l 
   - an integer n in [1:100] 

returns the index in l corresponding to n, when we consider l
as a probability distribution and n is a random number -}

choose :: [Int] -> Int -> Int

choose l n =
    let {
         select arg@(what,index) here =
        if (what<=0) then arg
        else if (here>=what) then (0,index)
         else (what-here,index+1);
     --
     maxProb = foldl (+) 0 l;
         indexValue = ceiling (((fromIntegral (n * maxProb))*0.01));
         (_,index) = foldl select (indexValue,1) l;
    } in index
    
{- genShape: Given the number of disjuncts wanted,
                   the remaining depth to go, 
                   and the current set of parameters,
it returns a list of structures (shapes) containing
                   - the number of atoms
           - a list of arguments for operators (also shapes) -}
genShape:: Int -> Int -> Params -> State StdGen [Shape]
genShape 0 _ _ = return []
genShape n 0 p = 
      do 
            r <- nextR
            let numDisj = choose (csize p) r
            rest <- genShape (n-1) 0 p
            return ((Shp numDisj []):rest)
genShape n maxdepth p =
    do { r <- nextR;
    r2 <- nextR;
    let {
         numDisj = choose (csize p) r;
         pc =  (fromIntegral((pop p) * numDisj))*0.01 ;
         floorpc = floor pc;
         ceilingpc = ceiling pc;
         numProps = if (floorpc == ceilingpc)
                       then floorpc
                       else if (((fromIntegral r2)*0.01) < ((fromIntegral ceilingpc) - pc)) 
                               then floorpc
                               else (ceilingpc)
        } in 
    do { rest <- genShape (n-1) maxdepth p;
         restint <- genShape (numDisj - numProps) (maxdepth-1) p;
         return ((Shp numProps restint):rest)
       }
       } 

{- genDisjunct : Given a shape, 
                 the current set of parameters, 
         a list of available variables and 
         an atom,
   it chooses the atoms and the operators to fill the shape and turn it into a formula, 
   which will not include said atom in its top level -}
genDisjunct:: Shape -> Params -> [Int] -> Formula -> State StdGen Formula
genDisjunct (Shp nump sh) p l bannedAtom = 
    let  
      end = ((sum (probsOp p)) == 0)
      finalnump = if end then (nump + (length sh)) else nump
      finalsh   = if end then [] else sh
      in do 
         props <- genProp finalnump p l bannedAtom
         ops <- genOps finalsh p l
         return (For (props++ops))

{- genProp : given the number of atoms wanted, 
                   the set of parameters
           the available variables,
           and an atom which is not allowed,
it returns the required number of atoms -}
genProp :: Int -> Params -> [Int] -> Formula -> State StdGen [Formula]
genProp 0 _ _ _ = return []
genProp nump p vlist bannedAtom = 
    do {
        rn  <- nextR;
        rn2 <- nextR;
        res <- genProp (nump-1) p vlist bannedAtom;
        posVar <- nextRn $ length vlist;
        let {
             probs = probsProp p res vlist; -- only symbols for available categories
             op = choose probs rn;
            } in
        if ((sum probs)== 0)
        then return (trace "Too few atomic symbols!!\n" res)
        else do {
                 case op of { -- [prop, nom, svar]
                              1 -> let { avail = takeUsedP (replicate (pvars p) 1) (bannedAtom:res) ;
                                         prop = choose avail rn2
                                       } in
                              do {
                                  f <- randNeg(Fprop prop) (pneg p);
                                  return(f:res)
                                 };
                              2 -> let { avail = takeUsedN (replicate (nomvars p) 1) (bannedAtom:res);
                                         nom = choose avail rn2
                                       } in
                              do {
                                  f <- randNeg(Fnom nom) (pneg p);
                                  return(f:res)
                                 };
                              3 -> let { avail = takeUsedV
                                                   (addPresent (replicate (stvars p) 0) vlist) (bannedAtom:res);
                                         var = if (all (== 0) avail)
                                                then vlist !! (posVar - 1)
                                                else choose avail rn2;
                                       } in
                              do {
                                  f<- randNeg(Fvar var) (pneg p);
                                  return (f:res)
                                 };
                            }
                }
       }

       
-- takeUsedP : Removes from the bitmap of all possible proposition symbols those already used
takeUsedP :: [Int] -> [Formula] -> [Int]
takeUsedP l [] = l
takeUsedP l ((Fprop n):fl) = takeUsedP ((take (n-1)l)++(0:(drop n l))) fl
takeUsedP l ((Fnot (Fprop n)):fl) = takeUsedP ((take (n-1)l)++(0:(drop n l))) fl
takeUsedP l (_:fl) = takeUsedP l fl

-- takeUsedN : Removes from the bitmap of all possible nominals those already used
takeUsedN :: [Int] -> [Formula] -> [Int]
takeUsedN l [] = l
takeUsedN l ((Fnom n):fl) = takeUsedN ((take (n-1)l)++(0:(drop n l))) fl
takeUsedN l ((Fnot (Fnom n)):fl) = takeUsedN ((take (n-1)l)++(0:(drop n l))) fl
takeUsedN l (_:fl) = takeUsedN l fl

-- takeUsedV : Removes from the bitmap of all possible variables symbols those already used
takeUsedV :: [Int] -> [Formula] -> [Int]
takeUsedV l [] = l
takeUsedV l ((Fvar n):fl) = takeUsedV ((take (n-1)l)++(0:(drop n l))) fl
takeUsedV l ((Fnot (Fvar n)):fl) = takeUsedV ((take (n-1)l)++(0:(drop n l))) fl
takeUsedV l (_:fl) = takeUsedV l fl

remove ::  [Int] -> [Int] -> [Int]
remove l [] = l
remove  list (n:nl) = remove ((take (n-1)list)++(0:(drop n list))) nl

-- addPresent : Adds to a bitmap
addPresent :: [Int] -> [Int] -> [Int]
addPresent l [] = l
addPresent list (n:l)   = if ((n==0)||(n>length list)) 
                           then addPresent list l
                           else addPresent ((take (n-1) list)++(1:(drop n list))) l

-- genOps : Given a list of shapes (formula structures), returns the 
-- formulas resulting from filling in the blanks in the shapes.
genOps :: [Shape] -> Params -> [Int] -> State StdGen [Formula]
genOps [] _ _ = return []
genOps sh@(s:shapes) p vlist =
    do 
       rn <- nextR
       rn2 <- nextR
       rn3 <- nextR
       posVar <- nextRn $ length vlist
       let probs =  probsOp p
           op = choose probs rn
           in do 
                 if ((sum probs) == 0)
                  then return []
                  else case op of 
                    1 -> do  -- BOX Case
                            let p' = p{mdepth = (mdepth p)-1}
                            orform <- genDisjunct s p' vlist (For [])
                            mod <- nextRn (mods p)
                            f <- randNeg (Fbox mod orform)(pneg p) 
                            res <- genOps shapes p' vlist
                            return (f:res)
                    2 -> do -- AT Case
                            let p' = p{atdepth = (atdepth p)-1}
                            nom <- nextRn (nomvars p)
                            chanceV' <- nextR
                            let chanceV = if ((pnom p == 0) || (nomvars p == 0)) then 100 else chanceV'
                            let atV = not ((pdown p) == 0) && (chanceV > 50)
                            let avail = addPresent (replicate (stvars p) 0) vlist
                            let var = if (all (== 0) avail)
                                         then vlist !! (posVar - 1)
                                         else choose avail rn2
                            let forbAtom = if (atV && (not ((sum avail) == 0))) 
                                              then (Fvar var)
                                              else (Fnom nom)
                            let orf =  genDisjunct s 
                                                   p'
                                                   vlist
                                                   forbAtom
                            if (atV && (not ((sum avail)== 0)))
                               then do 
                                       orform <- orf
                                       f <- randNeg (Fatv var orform) (pneg p)
                                       res <- genOps shapes p' vlist
                                       return (f:res)
                               else if (not ((pnom p == 0) || (nomvars p == 0))) 
                                       then do 
                                                orform <- orf
                                                f <- randNeg (Fat nom orform) (pneg p) 
                                                res <- genOps shapes p' vlist
                                                return (f:res)
                                       else genOps sh p vlist
                    3 -> do -- DOWN Case
                            -- the generation of \down x.\down y. is allowed
                            let p' = p{dwdepth = (dwdepth p)-1}
                            let avail = remove (replicate (stvars p) 1) vlist
                            let var = choose avail rn2
                            orform <- genDisjunct s
                                          p'
                                          (var:vlist)
                                          (For [])
                            f <- randNeg (Fdown var orform) (pneg p) 
                            res <- genOps shapes p' vlist
                            return  (f:res)
                    4 ->  do -- UNIV Case
                             let p' = p{umdepth = (umdepth p)-1}
                             orform <- genDisjunct s
                                                   p'
                                                   vlist
                                                   (For [])
                             f <- randNeg (Fubox  orform)(pneg p) 
                             res <- genOps shapes p' vlist
                             return (f:res)
                    5 ->  do -- INV Case
                             let p' = p{invdepth = (invdepth p)-1}
                             orform <- genDisjunct s
                                                   p'
                                                   vlist
                                                   (For [])
                             mod <- nextRn (mods p)
                             f <- randNeg (Fibox mod orform) (pneg p) 
                             res <- genOps shapes p' vlist
                             return (f:res)
                    other -> error ("Operator unknown: "++(show other))
                  

randNeg:: Formula -> Int -> State StdGen Formula
randNeg f n = 
    do { rn <- nextR;
     if (n > rn) then (return f) else (return (Fnot f))
       }
          

genDisjunctList :: [Shape] -> Params -> State StdGen [Formula]
genDisjunctList [] _ = return []
genDisjunctList (s:shapes) p =
    do {
    disj <- genDisjunct s p [] (For []);
    rdisj <- genDisjunctList shapes p;
    return (disj:rdisj)
    }

generateFormula ::  Params -> State StdGen String
generateFormula p = 
    do {
    shapes <- genShape (numclauses p) (gdepth p) p;
    gd <- genDisjunctList shapes p;
    newf <- mapM (sanitize2 p) gd; 
    return("begin\n" ++ (hyloresOut (Fand newf)) ++ "\nend\n");
       }

hmpro :: Formula -> Int
hmpro (Fprop _) = 1
hmpro (Fnom _) = 0
hmpro (Fvar _) = 0
hmpro (Fnot f) = hmpro f
hmpro (Fubox f) = hmpro f
hmpro (For fl) = sum (map hmpro fl)
hmpro (Fbox _ f) = hmpro f
hmpro (Fat _ f) = hmpro f
hmpro (Fatv _ f) = hmpro f
hmpro (Fdown _ f) = hmpro f

hmnom :: Formula -> Int
hmnom (Fprop _) = 0
hmnom (Fnom _) = 1
hmnom (Fvar _) = 0
hmnom (Fnot f) = hmnom f
hmnom (Fubox f) = hmnom f
hmnom (For fl) = sum (map hmnom fl)
hmnom (Fbox _ f) = hmnom f
hmnom (Fat _ f) = hmnom f
hmnom (Fatv _ f) = hmnom f
hmnom (Fdown _ f) = hmnom f


hmat :: Formula -> Int
hmat (Fprop _) = 0
hmat (Fnom _) = 0
hmat (Fvar _) = 0
hmat (Fnot f) = hmat f
hmat (Fubox f) = hmat f
hmat (For fl) = sum (map hmat fl)
hmat (Fbox _ f) = hmat f
hmat (Fat _ f) = 1 + (hmat f)
hmat (Fatv _ f) = hmat f
hmat (Fdown _ f) = hmat f

-- isVar:: Whether an atom is a state variable (1 if yes, 0 if no)
isVar :: Formula -> Int
isVar (Fvar _) = 1
isVar (Fnot (Fvar _)) = 1
isVar _ = 0

-- If a variable at a downarrow operator does not appear
-- in the scope, a prop. variable, nominal, or at is changed

sanitize2 :: Params -> Formula -> State StdGen Formula
sanitize2 p (Fdown n f) =
    if (looseVar n f)
       then do {
                rn <- nextR;
                let { c = [hmpro f, hmnom f, hmat f];
                      nz x = if (x == 0) then 0 else 1;
                      nzc = map nz c;
                      ch = choose nzc rn;
                    } in do {
                             rnp <- nextRn (c!!0);
                             rnn <- nextRn (c!!1);
                             rna <- nextRn (c!!2);
                             case ch of {
                                         1 -> return (Fdown n (changeProp rnp n f));
                                         2 -> return (Fdown n (changeNom rnn n f));
                                         3 -> return (Fdown n (changeAt rna n f));
                                        }
                            }
               }
       else do { res <- sanitize2 p f;
                 return (Fdown n res)
               }
sanitize2 p (Fnot f)    = do { res<- sanitize2 p f;
                             return (Fnot res)
                           }
sanitize2 p (Fubox f)    = do { res<- sanitize2 p f;
                             return (Fubox res)
                           }
sanitize2 p (Fibox n f)    = do { res<- sanitize2 p f;
                             return (Fibox n res)
                           }
sanitize2 p (Fbox n f)    = do { res<- sanitize2 p f;
                             return (Fbox n res)
                           }
sanitize2 p (Fat n f)    = do { res<- sanitize2 p f;
                             return (Fat n res)
                           }
sanitize2 p (Fatv n f)    = do { res<- sanitize2 p f;
                             return (Fatv n res)
                           }
sanitize2 p (For fl)    = do { res <- mapM (sanitize2 p) fl;
                             return (For res)
                             }
sanitize2 _ f = return f


looseVar :: Int -> Formula -> Bool
looseVar n f = not(elem n (listVars f))

listVars :: Formula -> [Int]
listVars (Fprop _)   = []
listVars (Fnom _)    = []
listVars (Fvar n)    = [n]
listVars (Fnot f)    = listVars f
listVars (Fubox f)   = listVars f
listVars (Fibox _ f)   = listVars f
listVars (For fl)    = concat (map listVars fl)
listVars (Fbox _ f)  = listVars f
listVars (Fat _ f)   = listVars f
listVars (Fatv n f)  = n:listVars f
listVars (Fdown _ f) = listVars f


changeProp :: Int -> Int -> Formula -> Formula
changeProp _ n (Fprop _) = Fvar n
changeProp _ _ (Fnom n) = Fnom n
changeProp _ _ (Fvar n) = Fvar n
changeProp pos n (Fnot f) = Fnot (changeProp pos n f)
changeProp pos n (Fbox m f) = Fbox m (changeProp pos n f) 
changeProp pos n (Fubox f) = Fubox (changeProp pos n f) 
changeProp pos n (Fibox m f) = Fibox m (changeProp pos n f) 
changeProp pos n (Fat m f) = Fat m (changeProp pos n f) 
changeProp pos n (Fatv m f) = Fatv m (changeProp pos n f) 
changeProp pos n (Fdown m f) = Fdown m (changeProp pos n f) 
changeProp pos n (For [f1]) = For [changeProp pos n f1]
changeProp pos n (For (f1:(f2:fl))) = if ((hmpro f1) < pos) 
                  then For (f1:[changeProp (pos - (hmpro f1)) n (For (f2:fl))])
                  else For ((changeProp pos n f1):(f2:fl))


changeNom :: Int -> Int -> Formula -> Formula
changeNom _ n (Fnom _)     = Fvar n
changeNom _ _ (Fprop n)    = Fprop n
changeNom _ _ (Fvar  n)    = Fvar n
changeNom pos n (Fnot f)   = Fnot (changeNom pos n f)
changeNom pos n (Fbox m f) = Fbox m (changeNom pos n f) 
changeNom pos n (Fubox f)  = Fubox (changeNom pos n f) 
changeNom pos n (Fibox m f)  = Fibox m (changeNom pos n f) 
changeNom pos n (Fat m f)  = Fat m (changeNom pos n f) 
changeNom pos n (Fatv m f) = Fatv m (changeNom pos n f) 
changeNom pos n (Fdown m f)= Fdown m (changeNom pos n f) 
changeNom pos n (For [f1]) = For [changeNom pos n f1]
changeNom pos n (For (f1:(f2:fl))) = if ((hmnom f1) < pos) 
                  then For (f1:[changeNom (pos - (hmnom f1)) n (For (f2:fl))])
                  else For ((changeNom pos n f1):(f2:fl))



changeAt :: Int -> Int -> Formula -> Formula
changeAt _ _ (Fnom n)     = Fvar n
changeAt _ _ (Fprop n)    = Fprop n
changeAt _ _ (Fvar  n)    = Fvar n
changeAt pos n (Fnot f)   = Fnot (changeAt pos n f)
changeAt pos n (Fbox m f) = Fbox m (changeAt pos n f) 
changeAt pos n (Fubox f)  = Fubox (changeAt pos n f) 
changeAt pos n (Fibox m f)  = Fibox m (changeAt pos n f) 
changeAt _ n (Fat _ f)  = Fatv n f 
changeAt pos n (Fatv m f) = Fatv m (changeAt pos n f) 
changeAt pos n (Fdown m f)= Fdown m (changeAt pos n f) 
changeAt pos n (For [f1]) = For [changeAt pos n f1]
changeAt pos n (For (f1:(f2:fl))) = if ((hmat f1) < pos) 
                  then For (f1:[changeAt (pos - (hmat f1)) n (For (f2:fl))])
                  else For ((changeAt pos n f1):(f2:fl))


generateFormulaList ::  Int -> Params -> State StdGen [String]
generateFormulaList 0 _ = return []
generateFormulaList  n p =  do {
                frm <- generateFormula p;
                lfrm <- generateFormulaList (n-1) p;
                return (frm:lfrm)
                   }

-- writeList : Given a filename, and a list of strings, 
--             writes the strings to a file with that name
writeList :: String -> Int -> [String] -> IO ()
writeList _ _ [] = return()
writeList fname n (f:fl) =  do {
                writeFile (fname ++ "." ++ (show n)++".cnf") f;
                writeList fname (n-1) fl 
                   }


-- nextR : Returns a fresh random number, range 1-100
nextR :: State StdGen Int
nextR = do {
        gen <- get;
        let (num, newgen) = randomR (1,100) gen
        in do { put newgen;
            return (num)
          }
        }

-- nextR : Returns a fresh random number, range 1-n
nextRn :: Int -> State StdGen Int
nextRn n = do {
        gen <- get;
        let (num, newgen) = randomR (1,n) gen
        in do { put newgen;
            return (num)
          }
        }

-- nextR : Returns a fresh random number list, range 1-100
-- nextRlist :: Int -> State StdGen [Int]
-- nextRlist n = 
--    do { gen <- get;
--     let { ff =  ( \ (nl,rng) -> \_ -> let (nn, nrng) = (randomR (1,100) rng) 
--                    in (nn:nl, nrng)) ;
--          (list, lastgen) = foldl 
--                              ff
--                             ([],gen) 
--                             [1..n] 
--           } in do { put lastgen;
--             return list
--             }
--     }

-- nextR : Returns a fresh random number list, range 1-n
nextRlistn :: Int -> Int -> State StdGen [Int]
nextRlistn range num = 
    do { gen <- get;
     let { ff =  ( \ (nl,rng) -> \_ -> let (nn, nrng) = (randomR (1,range) rng) 
                    in (nn:nl, nrng)) ;
          (list, lastgen) = foldl 
                               ff
                               ([],gen) 
                               [1..num] 
         } in do { put lastgen;
             return list
               }
       }

hyloresOut :: Formula -> String

hyloresOut (Fprop v) =  
    "p"++ (show v)
hyloresOut (Fnom v) =  
    "n"++ (show v)
hyloresOut (Fvar v) =  
    "x"++ (show v)
hyloresOut (Fand (fh:fh2:fl)) = 
    "(" ++ (hyloresOut fh) ++ " & " ++ (hyloresOut (Fand (fh2:fl))) ++ ")"
hyloresOut (Fand (fh:[])) = 
    hyloresOut fh
hyloresOut (For(fh:fh2:fl)) = 
    "(" ++ (hyloresOut fh) ++ " v " ++ (hyloresOut (For (fh2:fl))) ++ ")"
hyloresOut (For(fh:[])) = 
    hyloresOut fh
hyloresOut (Fnot(f)) =  
    "!" ++ hyloresOut f 
hyloresOut (Fbox i f) =  
    "([R" ++ (show i) ++ "]" ++ hyloresOut f ++ ")"
hyloresOut (Fubox  f) =   
    "([U]" ++ hyloresOut f ++ ")"
hyloresOut (Fibox i f) =   
    "([R" ++ (show i) ++ "i]" ++ hyloresOut f ++ ")"
hyloresOut (Fat i f) =  
    "(n" ++ (show i) ++ ":" ++ hyloresOut f ++ ")"
hyloresOut (Fatv i f) =  
    "(x" ++ (show i) ++ ":" ++ hyloresOut f ++ ")"
hyloresOut (Fdown i f) =  
    "(down (x" ++ (show i) ++ " " ++ hyloresOut f ++ "))"



{- below is Old code. Might be used later.

sanitize:: Params  -> Formula -> State StdGen Formula 
sanitize p f = do {res1 <- sanitize1 p [] f;
           sanitize2 p res1
           }


-- After sanitize1, all state variables are legally bound
sanitize1 :: Params -> [Int] -> Formula -> State StdGen Formula
sanitize1 p l (Fdown i f) =
    do { res <- sanitize1 p (i:l) f;
     return ( Fdown i res)
       }
sanitize1 p [] (Fvar 0) = 
    do { new <- genProp 1 p{ psvar = 0};
     case (head new) of
     { Fnot f -> return f;
       f -> return f;
       }
    }
sanitize1 p l (Fvar 0) = 
    do { rn <- nextRn (length l);
     return (Fvar (l!!(rn-1)))
       }
sanitize1 p [] (Fatv 0 f) = 
    do { rn <- nextRn (nomvars p);
     res <- sanitize1 p [] f;
     return (Fat rn res)
       }
sanitize1 p l (Fatv 0 f) = 
    do { rn <- nextRn (length l);
     res <- sanitize1 p l f;
     return (Fatv (l!!(rn-1)) res)
       }
sanitize1 p l (Fnot f) = 
    do { res <- sanitize1 p l f;
     return (Fnot res)
     }
sanitize1 p l (Fubox f) = 
    do { res <- sanitize1 p l f;
     return (Fubox res)
     }
sanitize1 p l (Fbox n f) = 
    do { res <- sanitize1 p l f;
     return (Fbox n res)
     }
sanitize1 p l (For fl) = 
    do { res <- mapM (sanitize1 p l) fl;
     return (For res)
     }
sanitize1 p l (Fat n f) = 
    do { res <- sanitize1 p l f;
     return (Fat n res)
     }
sanitize1 _ _ f = return f

-}
