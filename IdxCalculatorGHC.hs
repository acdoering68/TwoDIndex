module Main where 
import Indexff 
import System



-- onemux_addl al (a,b)
-- onemux_noadds (a,b)


html_head  =  [" <!DOCTYPE HTML PUBLIC -//AS//DTD HTML 3.0 Haskell Skript generated//EN>",
               "<HTML>",
               "<HEAD>",
               "<TITLE>Andreas C. Döring's Home</TITLE>",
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

