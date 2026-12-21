module Main where 
import Onemuxres
import Onemuxresstruct
import Indexff 
import System(getArgs)

rations :: [(Int,Int)] -> [Float]
rations l = map (\(a,b)->(fromInt a)/((fromInt a)+(fromInt b))) l


histogramm maxv minv secs l = [(length . (filter (==si))) (map (\v -> floor ((v-minv)/(maxv-minv)*(fromInt secs))) l)|si<-[0..secs-1]]



omr_prs = zip (map (1+) omr) [(a,b)|a<-[3,5..127],b<-[3,5..a]]

-- just for test : output latex image where loss is 0 

make_texpicblock :: [(Int,Int)]->String
make_texpicblock l = foldl ( \  str (a,b) ->
                              "\\put(" ++ (show a) ++ "," ++ (show b) ++
                              "){\\line(0,1){1}}\n" 
                            ++ str) "" l 

-- make_texbars :: [Int] -> String 
make_texbars namest start inc l =  snd (foldl ( \  ((i,v),str) a ->((5-i,v+inc),str++
                              "\\bar{" ++ (show a) ++
                              "}{"++(show i)++"}["++namest++(show v)++"]\n" 
                            )) ((2,start),"") l)
-- print_to_file "name" 
--  make_texpicblock (map snd (filter (\(h,_) -> h==0)  omr_prs))
-- writeFile "apic1.tex" (make_texpicblock (map snd (filter (\(h,_) -> h==0)  omr_prs)))
--  writeFile "apic1.tex" (make_texpicblock (map snd (filter (\(h,_) -> h==0) (omr_prs2 indexing_results_3_101)))
-- writeFile "apic2.tex" (make_texpicblock (map snd (filter (\ (h,(a,b)) -> 10*h > a*b) omr_prs)))
-- writeFile "apic3.tex" (make_texpicblock (map snd (filter (\ (h,(a,b)) -> 10*h > 2*a*b) omr_prs)))

main = do args<-getArgs 
          let (lowbs:highbs:_)= args;lowb=(fst ( head  (readsPrec 0 lowbs))); highb=(fst ( head  (readsPrec 0 highbs)))
           in print (lowb,highb,[[onemux_noadds (a,b)|b<-[3,5..a]]|a<-[lowb,(lowb+2)..highb]])

-- (map snd (filter (\(h,_) -> h==0) (zip (map (1+) (omr2 indexing_results_3_101)) [(a,b)|a<-[3,5..127],b<-[3,5..a]])))

-- (histogramm 1.0 0.0 10 (rations (eval_lossbyl indexing_results)))
-- make_texbars "$<$" 10 10 ^^^^
-- 

addldiff al = map (\ (h,(a,b)) -> ( h-(onemux_addl al (a,b))+a*b,(a,b)) ) (omr_prs2 indexing_results)

-- 
