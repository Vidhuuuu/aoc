ids =: 0 ". 'm' fread '../input/day1/sample'
freq =: (~. ids) ,. #/.~ ids

asc =: freq /: 1 {"1 freq
dsc =: freq \: 1 {"1 freq

echo 'part 1: ' , ": */{."1 (3 {. dsc)
echo 'part 2: ' , ": */{."1 (3 {. asc)
