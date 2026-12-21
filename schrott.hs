quadidx d1 d2 amat a b = let al = length (binrep d1)
                             bl = length (binrep d2)
                      in bin2int (concat  (multiplyMat 
                                          (concat (multiplyMat  (transpose [(binrepl al a) ++ (take bl (repeat 1))])
                                                                [(binrepl bl b) ++ (take al (repeat 1))])) 
                                           amat))


cond_met (a',b') = let (a,b) = cancel_twodiv (a',b') in (a==b || (a-1==b) || (a==b-1)) ||
                                                        (bitdisj (a,b)) || (bitdisj (a-1,b)) || (bitdisj (a,b-1)) ||
                                                         (any id [b+(a `div` (2*tty))*tty+ (a `mod` (powersof 2)!!y) == ttx ||
                                                                  b+a-(a `div` (2*tty))*tty-(a `mod` tty) == ttx ||
                                                                  a+(b `div` (2*tty))*tty+ (b `mod` (powersof 2)!!y) == ttx ||
                                                                  b+a-(b `div` (2*tty))*tty-(b `mod` tty) == ttx     
                                                                 |x<-twopt (a+b-1),ttx<-(powersof 2)!!x,y<-[0..x-1],tty<-(powersof 2)!!y])
