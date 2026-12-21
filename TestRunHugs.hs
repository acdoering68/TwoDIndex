#! /home/RBR/RBR/pub/haskell-compilers/hugs/bin/runhugs +l
\begin{code}

module Main where 
import System

main = do args<-getArgs 
          let (as:_)= args
              a=(fst ( head  (readsPrec 0 as))) 
           in print "Hello World"

\end{code}


\end{code}
