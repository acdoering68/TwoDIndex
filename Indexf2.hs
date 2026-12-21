module Indexf2 where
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

onemux d1 d2 a b = let t2 = twop d2;rb2=2*(twop (d2-t2)) in if b>=t2 then a*(rb2)+(b-t2)+t2*d1    
                                                 else a*t2+b

cancel_twodiv (a,b) = if (odd a) || (odd b) then (a,b) else cancel_twodiv (a `div` 2,b `div` 2)
bitdisj (a,b) = all id (zipWith ( \ai bi -> ai/=1 || bi/=1) (reverse ( binrep a)) (reverse (binrep b))) 

tt (a,b) = twopt (a+b-1)
cond_met (a',b') = let (a,b) = cancel_twodiv (a',b') in (a==b || (a-1==b) || (a==b-1)) ||
                                                        (bitdisj (a,b)) || (bitdisj (a-1,b)) || (bitdisj (a,b-1)) ||
                                                         (any id [b+(a `div` (2*tty))*tty+ (a `mod` (powersof 2)!!y) == ttx ||
                                                                  b+a-(a `div` (2*tty))*tty-(a `mod` tty) == ttx ||
                                                                  a+(b `div` (2*tty))*tty+ (b `mod` (powersof 2)!!y) == ttx ||
                                                                  b+a-(b `div` (2*tty))*tty-(b `mod` tty) == ttx     
                                                                 |x<-[floorlog 2 (a+b-1)],ttx<-[(powersof 2)!!x],y<-[0..x-1],tty<-[(powersof 2)!!y]])

minimal_grow (a,b) = head [(ai,bi)|i1<-[0..],i2<-[0..i1],ai<-[a+i1-i2],bi<-[b+i2],cond_met (ai,bi)]

opt_concat (d1,d2) = let b1=twopt d1;b2=twopt d2 in (b2-1)*(d1-1) < (b1-1)*(d2-1)
concattp (d1,d2) = let b1=twopt d1;b2=twopt d2 in (min (b2*(d1-1)+d2) (b1*(d2-1)+d1))-1 -- -d1*d2

roundup_bitsprec al a = let tp = (powersof 2)!!((floorlog 2 (twopt a))-al) in if a `mod` tp == 0 then a else tp*((a `div` tp)+1)

onemux_addl al (a,b) = let c1 = roundup_bitsprec al a;t2 =(twop b); c2 = roundup_bitsprec al b;t1 =(twop a) 
                        in min (c1*t2+(concattp (a,b-t2))) (c2*t1+(concattp (b,a-t1)))

sumpair (a,b) = a+b
onemux_noadd (a,b) =let t2 =(twop b); t1 =(twop a) in  min (sumpair (minimal_grow (t2*a,(concattp (a,b-t2))))) (sumpair ( minimal_grow(t1*b,(concattp (b,a-t1)))))

--   [(onemux_addl al (25,41))-23*41|al<-[1..5]]

concats_cache = [[concattp (a,b) | a<-[3,5..b]]|b<-[3,5..127]]
 
onemux_noadds (a,b) = let t2 =(twop b); t1 =(twop a) in (minimal_grow (t2*a,(concattp (a,b-t2))),minimal_grow(t1*b,(concattp (b,a-t1))))

eval_lossby (a,b) (p@(p1,p2),q@(q1,q2)) = 
         if sumpair p < sumpair q 
             then let  t2 =twop b;conc=concattp (a,b-t2) in (conc-(a*(b-t2))+1,p1+p2-conc-t2*a) 
             else let  t1 =twop a; conc=concattp (b,a-t1) in (conc-(b*(a-t1))+1,p1+p2-conc-t1*b)

-- rations :: [(Int,Int)] -> [Float]
-- rations l = map (\(a,b)->(fromInt a)/((fromInt a)+(fromInt b))) l


-- histogramm maxv minv secs l = [(length . (filter (==si))) (map (\v -> floor ((v-minv)/(maxv-minv)*(fromInt secs))) l)|si<-[0..secs-1]]

