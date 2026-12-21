-- #! /home/RBR/RBR/pub/haskell-compilers/hugs/bin/runhugs +l
-- \begin{code}
-- this is the cgi-interface for getting a good solution for 
-- the indexing problem
-- there is a front-end using FORMS 
-- which gives three parameters: 
-- a,b, and l l is the adder-length, where l= 0 
-- indicates a adderless method

module Main where 
import Indexff 
import System



-- onemux_addl al (a,b)
-- onemux_noadds (a,b)


html_head  =  [" <!DOCTYPE HTML PUBLIC -//AS//DTD HTML 3.0 Haskell Skript generated//EN>",
               "<HTML>",
               "<HEAD>",
               "<TITLE>Index Computation VHDL source</TITLE>",
               "</HEAD>",
               "",
               "<BODY>",
               "<H1>Index Computation VHDL source</H1>",
               "<listing>"]
html_tail = ["</listing>",
             "-- Report Problems to <A HREF=\"mailto:doering@iti.mu-luebeck.de\">doering@iti.mu-luebeck.de</A>",
             "</BODY>",
             "</HTML>"]

main = do args<-getArgs 
          let (as:bs:ls:_)= args
              a=(fst ( head  (readsPrec 0 as))) 
              b=(fst ( head  (readsPrec 0 bs)))
              l=(fst ( head  (readsPrec 0 ls)));
           in putStr (unlines ( html_head ++ (showvhdlCAcombine (a,b,l)) ++ html_tail))

-- \end{code}
