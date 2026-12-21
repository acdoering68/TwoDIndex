module Indexff where
import List


-- 2-ary indexing functions
-- examples 

-- [if b>=16 then 3*128+4*(a `mod` 32) + (b `mod` 4) else (a `mod` 32) * 16 + (b `mod` 16) | a<-[0..23],b<-[0..19]]


binrep :: Int -> [Int]
binrep a = if a == 0 then [] else (binrep (a `div` 2))++[a `mod` 2]

bin2int :: [Int] -> Int 
bin2int [] = 0
bin2int bl = snd (bin2inth bl) 
  where bin2inth [] = (1,0) 
        bin2inth (b:bs) = let (pt,v) = bin2inth bs in (2*pt,b*pt+v)

binrepl l a = reverse (take l (map (`mod` 2) (iterate (`div` 2) a)))

-- GF(2) mul is logical AND, i.e. 
bmul 1 1 = 1 
bmul _ _ = 0
-- Add is xor
badd a b = if a == b then 0 else 1

multiplyMat a b = [[row `dot` col | col<- (transpose b)] | row<-a]
                 where v `dot` w = foldl badd 0 (zipWith bmul v w)


vals  d1 d2 f = [f i1 i2| i1<-[0..d1-1],i2<-[0..d2-1]]
check d1 d2 f = (length . nub) (vals d1 d2 f)

powersof n = iterate (*n) 1

concatf l a b = b + a*((powersof 2)!!l)

loss d1 d2 f = (foldl max 0 (vals d1 d2 f)) - d1*d2 + 1

linearidx :: Int ->Int ->[[Int]] -> Int -> Int -> Int
linearidx d1 d2 amat a b = let al = length (binrep d1)
                               bl = length (binrep d2)
                      in bin2int (concat (multiplyMat  [(binrepl al a) ++ (binrepl bl b)] amat))

-- example 3x3 : with (concatf 2) loss is 2
-- 
-- ok this is a 4 by 4 matrix but it is for the indexing problem 3 times 3
mat3x3  :: [[Int]]
mat3x3  = [[1,1,0,0],
           [0,1,0,0],
           [0,0,1,1],
           [0,0,0,1]]

-- matsnxn 2 = 

-- quadratic
-- quadidx :: Int ->Int ->[[Int]] -> Int -> Int -> Int
quadidx d1 d2 amat a b = let al = length (binrep d1)
                             bl = length (binrep d2)
                      in bin2int (concat  (multiplyMat 
                                          [concat (multiplyMat  (transpose [(binrepl al a) ++ (take bl (repeat 1))])
                                                                [(binrepl bl b) ++ (take al (repeat 1))])] 
                                           amat))


twop d = if d<2 then 1 else 2*(twop (d `div` 2))

twopt d = let td = twop d in if td==d then d else 2*td

floorlog b n = if n==1 then 0 else if n<b then 1 else 1+(floorlog b (n `div` b)) 

commonpt a b = if (even a) && (even b) then 2*commonpt (a `div` 2)  (b `div` 2) else 1

onemux d1 d2 a b = let t2 = twop d2;rb2=2*(twop (d2-t2)) in if b>=t2 then a*(rb2)+(b-t2)+t2*d1    
                                                 else a*t2+b

splitpt a = if odd a then (1,a) else let (p,ah) = splitpt (a `div` 2) in (2*p,ah)

cancel_twodiv (a,b) = if (odd a) || (odd b) then (a,b) else cancel_twodiv (a `div` 2,b `div` 2)
bitdisj (a,b) = all id (zipWith ( \ai bi -> ai/=1 || bi/=1) (reverse ( binrep a)) (reverse (binrep b))) 

tt (a,b) = twopt (a+b-1)
cond_met (a',b') = let (a,b) = cancel_twodiv (a',b') in (a==b || (a-1==b) || (a==b-1)) ||
                                                        (bitdisj (a,b)) || (bitdisj (a-1,b)) || (bitdisj (a,b-1)) ||
                                                         (any id [b+(a `div` (2*tty))*tty+ (a `mod` tty) == ttx ||
                                                                  b+a-(a `div` (2*tty))*tty-(a `mod` tty) == ttx ||
                                                                  a+(b `div` (2*tty))*tty+ (b `mod` tty) == ttx ||
                                                                  b+a-(b `div` (2*tty))*tty-(b `mod` tty) == ttx     
                                                                 |x<-[floorlog 2 (a+b-1)],ttx<-[(powersof 2)!!x],y<-[0..x-1],tty<-[(powersof 2)!!y]])

minimal_grow (a,b) = head [(ai,bi)|i1<-[0..],i2<-[0..i1],ai<-[a+i1-i2],bi<-[b+i2],cond_met (ai,bi)]

-- expects a pair of odds for which cond_met is true, gives which one
-- ok a dedicated data type would be nice but when using the numbers as 
-- the table in my paper seems adequate, too
whichcondh (a,b)  | (a==b) || (a-1==b)  = 0 -- banking 1
                  | (a==b-1)            = 1 -- banking swapped
                  | (bitdisj (a,b))     = 2 -- address bit inversion 1
                  | (bitdisj (a-1,b))   = 3 -- address bit inversion 2
                  | (bitdisj (a,b-1))   = 4 -- address bit inversion 3
                  | otherwise           = 5 + y -- rotate and invert by y
     where
       x = floorlog 2 (a+b-1)
       ttx = (powersof 2)!!x
       y = head $ filter (\ yi ->let tty=(powersof 2)!!yi in  b+(a `div` (2*tty))*tty+ (a `mod` tty) == ttx ||
                                                           b+a-(a `div` (2*tty))*tty-(a `mod` tty) == ttx ||
                                                           a+(b `div` (2*tty))*tty+ (b `mod` tty) == ttx ||
                                                           b+a-(b `div` (2*tty))*tty-(b `mod` tty) == ttx) [0..x-1]      

whichcond :: (Int,Int) -> (Int,Int,Int,Int)
whichcond (a',b') = let (a,b) = cancel_twodiv (a',b') in (a' `div` a,a,b,whichcondh (a,b)) 


opt_concat (d1,d2) = let b1=twopt d1;b2=twopt d2 in (b2-1)*(d1-1) < (b1-1)*(d2-1)
concattp (d1,d2) = let b1=twopt d1;b2=twopt d2 in (min (b2*(d1-1)+d2) (b1*(d2-1)+d1))-1 -- -d1*d2

-- this definition works only if a needs more than al bits
-- roundup_bitsprec al a = let tp = (powersof 2)!!((floorlog 2 (twopt a))-al) in if a `mod` tp == 0 then a else tp*((a `div` tp)+1)

roundup_bitsprec al a = let tp = (powersof 2)!!(max 0 ((floorlog 2 (twopt a))-al)) 
                        in  if a `mod` tp == 0 then a else tp*((a `div` tp)+1)

onemux_addl al (a,b) = let c1 = roundup_bitsprec al a;t2 =(twop b); c2 = roundup_bitsprec al b;t1 =(twop a) 
                        in (min (c1*t2+(concattp (a,b-t2))) (c2*t1+(concattp (b,a-t1)))) + 1

sumpair (a,b) = a+b
onemux_noadd (a,b) =let t2 =(twop b); t1 =(twop a) in  min (sumpair (minimal_grow (t2*a,(concattp (a,b-t2))))) (sumpair ( minimal_grow(t1*b,(concattp (b,a-t1)))))

--   [(onemux_addl al (25,41))-23*41|al<-[1..5]]

concats_cache = [[concattp (a,b) | a<-[3,5..b]]|b<-[3,5..127]]
 
onemux_noadds (a,b) = let t2 =(twop b); t1 =(twop a) in (minimal_grow (t2*a,(concattp (a,b-t2))+1),minimal_grow(t1*b,(concattp (b,a-t1))+1))

eval_lossby (a,b) (p@(p1,p2),q@(q1,q2)) = 
         if sumpair p < sumpair q 
             then let  t2 =twop b;conc=concattp (a,b-t2) in (conc-(a*(b-t2))+1,p1+p2-conc-t2*a) 
             else let  t1 =twop a; conc=concattp (b,a-t1) in (conc-(b*(a-t1))+1,q1+q2-conc-t1*b)
-- should be +1 here, too, change it when we have the new results.


map_results f (fst,lst,l) = [f (a,b) li |(a,lh)<-zip [fst,fst+2..lst] l,(b,li)<-zip [3,5..a] lh]
-- main = do args<-getArgs 
--          let (lowbs:highbs:_)= args;lowb=(fst ( head  (readsPrec 0 lowbs))); highb=(fst ( head  (readsPrec 0 highbs)))
--           in print (lowb,highb,[[onemux_noadds (a,b)|b<-[3,5..a]]|a<-[lowb,(lowb+2)..highb]])



eval_lossbyl resstr =   map_results eval_lossby  resstr

-- omr2 (_,_,l) =  map (\ (p,q) -> (min (sumpair p) (sumpair q))- (concat l)
omr_prs2 (_,_,l) = map (\ ((p,q),(a,b)) ->((min (sumpair p) (sumpair q))-a*b,(a,b)))  (zip (concat l) [(a,b)|a<-[3,5..127],b<-[3,5..a]])

-- (histogramm 1.0 0.0 10 (rations (eval_lossbyl indexing_results)))

-- continued here in May 2000, after paper for FPL had been accepted:
-- what I need is comparison of onemuxaddl better than onemux_noadd!

onemux_addls al (a,b) = let c1 = roundup_bitsprec al a;t2 =(twop b); c2 = roundup_bitsprec al b;t1 =(twop a) 
                         in  ((c1*t2,(concattp (a,b-t2))),(c2*t1,(concattp (b,a-t1))))
-- let lowb=3;highb=17 in  [[onemux_addl 4 (a,b)|b<-[3,5..a]]|a<-[lowb,(lowb+2)..highb]]


int2vhdlstring :: Int -> String
int2vhdlstring n = "\"" ++ (map ("01"!!) (binrep n)) ++ "\""

-- dto. with length
int2vhdlstringl :: Int -> Int -> String
int2vhdlstringl l n =  let br =(binrep n) in "\"" ++ (take (l-(length br)) (repeat '0'))++ (map ("01"!!) br)  ++ "\""


stuffstr r v = let dl = (floorlog 2 r) -  (floorlog 2 v) in
                if dl>0 then "\"" ++ (take dl (repeat '0')) ++ "\"&" else ""

-- note that some synthesizers (such as synopsys) do (did?) not support  zero slices
-- hence we can stuff only if it is needed.
dufunctionnoadd  :: (Int,Int,Int,Int) -> [String]
dufunctionnoadd (pt,a,b,0) =    ["IF s='0' THEN", -- banking
   " RETURN a(a'LEFT DOWNTO " ++ (show lpt)   ++ "&'0'" ++ (lptd "a") ++  "; ",
   "ELSE",
   " RETURN "++ stuff ++ "b(b'LEFT DOWNTO " ++ (show lpt)   ++ "&'1'" ++ (lptd "b") ++ ";",
   "END IF;"]
  where lpt = floorlog 2 pt
        lptd c = if pt == 1 then  "" else "&" ++ c ++ "(" ++ (show (lpt-1)) ++ " DOWNTO 0)"
        stuff  = if (floorlog 2 a) /= (floorlog 2 b) then "'0'&" else ""
dufunctionnoadd (pt,a,b,1) =    ["IF s='1' THEN", -- banking swapped
   " RETURN b(b'LEFT DOWNTO " ++ (show lpt)   ++ "&'0'" ++ (lptd "b") ++  "; ",
   "ELSE",
   " RETURN "++ stuff ++ "a(a'LEFT DOWNTO " ++ (show lpt)   ++ "&'1'" ++ (lptd "a") ++ ";",
   "END IF;"]
  where lpt = floorlog 2 pt
        lptd c = if pt == 1 then  "" else "&" ++ c ++ "(" ++ (show (lpt-1)) ++ " DOWNTO 0)"
        stuff  = if (floorlog 2 a) /= (floorlog 2 b) then "'0'&" else ""
dufunctionnoadd (pt,a,b,2) =    ["IF s='1' THEN", -- ab inv 1
     " RETURN " ++ (stuffstr (a+b) a) ++"a XOR "++(int2vhdlstringl (1 + floorlog 2 (a+b)) b)++";",
     "ELSE",
     " RETURN " ++ (stuffstr (a+b) b) ++"b XOR "++(int2vhdlstringl (1 + floorlog 2 (a+b)) a)++";",
     "END IF;"]
-- is the length of bitstring always correct?!
dufunctionnoadd (pt,a,b,3) =    ["IF s='1' THEN", -- ab inv 2
     " RETURN " ++ (stuffstr (a+b) a) ++"a XOR "++(int2vhdlstringl (1 + floorlog 2 (a+b)) b)++";",
     "ELSE",
     " RETURN " ++ (stuffstr (a+b) b) ++"b XOR "++(int2vhdlstringl (1 + floorlog 2 (a+b)) (a-1))++";",
     "END IF;"]
dufunctionnoadd (pt,a,b,4) =    ["IF s='1' THEN", -- ab inv 3
     " RETURN " ++ (stuffstr (a+b) a) ++"a XOR "++(int2vhdlstringl (1 + floorlog 2 (a+b)) (b-1))++";",
     "ELSE",
     " RETURN " ++ (stuffstr (a+b) b) ++"b XOR "++(int2vhdlstringl (1 + floorlog 2 (a+b)) a)++";",
     "END IF;"]
dufunctionnoadd (pt,a,b,k) =   ["IF s='1' THEN", -- rotate and invert
     " RETURN a("++sy++")&\""++fa ++"\"&a(a'LEFT DOWNTO " ++sy++"+2)&(NOT a("++sy++"&a("++sy++"-1 DOWNTO 0);",
     "ELSE",
     " RETURN \""++fb++ "\"&(b XOR "++(int2vhdlstring (2^x-1))++");",
     "END IF;"]
  where y = k-5
        sy = show y
        fa = take (x-(floorlog 2 a)) (repeat '0')
        fb = take (x-(floorlog 2 b)) (repeat '0')
        x = floorlog 2 (a+b-1)


dufunctionadd  :: (Int,Int,Int,Int) -> [String]
dufunctionadd (pt,a,b,l) =  ["IF s='1' THEN",
       " RETURN " ++ fa ++"& a;",
       "ELSE",
       " RETURN (" ++ fb ++"& b) + " ++ adda ++ ";",
       "END IF;"]
   where  x = floorlog 2 (a+b-1)
          fa = take (x-(floorlog 2 a)) (repeat '0')
          fb = take (x-(floorlog 2 b)) (repeat '0')
          adda = int2vhdlstring (roundup_bitsprec l a)

showaddl 0 = "noadd"
showaddl l = "add"++(show l)


vhdlDUcombine_header =  ["-- This funtion computes the disjoint union of two index ranges"]

showvhdlDUcombine :: (Int,Int,Int) -> [String]
showvhdlDUcombine (a,b,l) =   ["FUNCTION " ++ functionname  ++
  "(a : std_logic_vector(" ++ (show (floorlog 2 a)) ++ "  DOWNTO 0);" ++  
  " b : std_logic_vector(" ++ (show (floorlog 2 b)) ++ "  DOWNTO 0);" ++ 
  " s : std_logic)" ++
  "RETURN  std_logic_vector(" ++ (show (floorlog 2 (r-1))) ++ "  DOWNTO 0) IS",
  "BEGIN"] ++
  (if l==0 then 
    dufunctionnoadd (commonpt ma mb,ma,mb,whichcondh (ma,mb))
   else 
    dufunctionadd (commonpt (roundup_bitsprec l a) b,a,b,l))++
  [
  "END FUNCTION " ++ functionname ++";"]
  where functionname = "F"++(show a) ++ "u" ++ (show b) ++ (showaddl l) 
        (ma,mb)  = minimal_grow (a,b)
        r        = ma + mb     

showoptconcat :: Int -> Int -> String -> String -> String
showoptconcat d1 d2 s1 s2 = if opt_concat (d1,d2) then s1 ++ "&" ++ s2 else s2 ++ "&" ++ s1

showvhdlCAcombine :: (Int,Int,Int) -> [String]
showvhdlCAcombine (a,b,l) = ["CONSTANT CcombinedSize "++(show a) ++"x" ++ (show b) ++ (showaddl l) ++ 
                             ": integer :=" ++(show ressize)++";",""] ++
                             (showvhdlDUcombine (t1,t2,l))
                             ++ ["",
                             "-- This function computes the cartesian product of two index ranges",
                             "FUNCTION " ++ functionname  ++
                             "(a : std_logic_vector(" ++ (show (floorlog 2 a)) ++ "  DOWNTO 0);" ++  
                             " b : std_logic_vector(" ++ (show (floorlog 2 b)) ++ "  DOWNTO 0))" ++
                             "RETURN  std_logic_vector(" ++ (show (floorlog 2 (ressize))) ++ "  DOWNTO 0) IS",
                             "BEGIN",
                             " RETURN F"++(show t1) ++ "u" ++ (show t2) ++ (showaddl l) ++
                             "("++p1 ++","++ p2 ++  
                             ","++ ps ++")" ++ -- 3rd parameter: select is highest bit of part'ned arg
                             (if apt > 1 then "&a(" ++ (show ((floorlog 2 apt)-1)) ++" DOWNTO 0)" else "") ++
                             (if bpt > 1 then "&b(" ++ (show ((floorlog 2 bpt)-1)) ++" DOWNTO 0)" else "") ++
                             ";",
                             "END FUNCTION " ++ functionname  ++";"]
           where (apt,ah) = splitpt a 
                 (bpt,bh) = splitpt b
                 lapt = floorlog 2 apt
                 lbpt = floorlog 2 bpt
                 ahs = " DOWNTO " ++ (show lapt) ++ ")"
                 bhs = " DOWNTO " ++ (show lbpt) ++ ")"
                 ahr = ah - (twop ah)
                 bhr = bh - (twop bh)
                 ((al1,bl1),(al2,bl2)) = if l==0 then onemux_noadds (ah,bh) else onemux_addls l (ah,bh)
                 (t1,t2,ps,p1,p2) = if (al1+bl1)<(al2+bl2) 
                               then (al1,bl1,"b(b'HIGH)",
                                     "a&b(b'HIGH-1 " ++ bhs,
                                      showoptconcat ah bhr   "a" 
                                       ("b(" ++ (show (lbpt + (floorlog 2 bhr))) ++ 
                                            " DOWNTO " ++ (show lbpt) ++")" )
                                    )
                               else (al2,bl2,"a(a'HIGH)",
                                     "b(b'HIGH "++bhs++"&a(a'HIGH-1 "++ahs,
                                      showoptconcat bh ahr   "b" 
                                       ("a(" ++ (show (lapt + (floorlog 2 ahr))) ++ 
                                            " DOWNTO " ++ (show lapt) ++")" )
                                     )
                 ressize = apt*bpt*(t1+t2)
                 functionname = "F"++(show a) ++ "x" ++ (show b) ++ (showaddl l)

                 
                  
