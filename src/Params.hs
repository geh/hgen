module Params

where 

data Params = Prms{
	       numinst       ::Int, -- Number of Instances to Generate.
	       numclauses    ::Int, -- Number of Clauses to Generate per Instance.
	       csize         ::[Int], -- Size of a Clause. (ie [1,1,1] means same chance for length 1,2 or 3)
	       mods          ::Int, -- Number of Modalities.
	       gdepth        ::Int, -- Global (maximum) Depth
	       force_depths  ::Bool, -- whether or not to impose strict maximum depths per operator
	       mdepth        ::Int, -- Modal Depth.
	       atdepth       ::Int, -- @ Depth.
	       dwdepth       ::Int, -- Downarrow Depth.
	       umdepth       ::Int, -- Universal Modality Depth.
           invdepth      ::Int, -- Inverse Modality Depth. 
	       pvars         ::Int, -- Number of prop vars.
	       nomvars       ::Int, -- Number of nominals.
	       stvars        ::Int, -- Number of state variables.
	       pmod          ::Int, -- Probability of a modal operator.
	       pat           ::Int, -- Probability of an @ operator 
	       pdown         ::Int, -- Probability of a downarrow operator
	       puniv         ::Int, -- Probability of an universal modality
           pinv          ::Int, -- Probability of an inverse modality
	       pprop         ::Int, -- Probability of a proposition
	       pnom          ::Int, -- Probability of a nominal
	       psvar         ::Int, -- Probability of a state variable
	       pneg          ::Int, -- Probability of a negation 
           pop           ::Int,  -- Probability of an operator
           savefile      ::Bool  -- Whether to save configuration file or not
           } 

instance Show Params where
  show p  = "Number of Instances to Generate           : numinst = " ++ show (numinst p) ++ "\n" ++
            "Number of Clauses to Generate per Instance: numclauses = " ++ show (numclauses p) ++ "\n" ++
	        "Size of a Clause                          : csize = " ++ show (csize p) ++ "\n" ++
	        "Number of Modalities                      : mods = " ++ show (mods p) ++ "\n" ++
	        "Global (maximum) Depth                    : gdepth = " ++ show (gdepth p) ++ "\n" ++
	        "Enformce maximum depths?                  : force_depths = " ++ show (force_depths p) ++ "\n" ++
	        "Modal Depth                               : mdepth = " ++ show (mdepth p) ++ "\n" ++
	        "@ Depth                                   : atdepth = " ++ show (atdepth p) ++ "\n" ++
	        "Downarrow Depth                           : dwdepth = " ++ show (dwdepth p) ++ "\n" ++
	        "Universal Modality Depth                  : umdepth = " ++ show (umdepth p) ++ "\n" ++
            "Inverse Modality Depth                    : invdepth = " ++ show (invdepth p) ++ "\n" ++
	        "Number of propositional variables         : pvars = " ++ show (pvars p) ++ "\n" ++
	        "Number of nominals                        : nomvars = " ++ show (nomvars p) ++ "\n" ++
	        "Number of state variables                 : stvars = " ++ show (stvars p) ++ "\n" ++
	        "Probability of a modal operator           : pmod = " ++ show (pmod p) ++ "\n" ++
	        "Probability of an @ operator              : pat = " ++ show (pat p) ++ "\n" ++
	        "Probability of a downarrow operator       : pdown = " ++ show (pdown p) ++ "\n" ++
	        "Probability of an universal modality      : puniv = " ++ show (puniv p) ++ "\n" ++
            "Probability of an inverse modality        : pinv = " ++ show (pinv p) ++ "\n" ++
	        "Probability of a propositional variable   : pprop = " ++ show (pprop p) ++ "\n" ++
	        "Probability of a nominal                  : pnom = " ++ show (pnom p) ++ "\n" ++
	        "Probability of a state variable           : psvar = " ++ show (psvar p) ++ "\n" ++
	        "Probability of a negation                 : pneg = " ++ show (pneg p) ++ "\n" ++
            "Probability of an operator                : pop = " ++ show (pop p) ++ "\n" ++
            "Save configuration File?                  : savefile = " ++ show (savefile p) ++ "\n"
      


