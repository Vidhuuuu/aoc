waypoints =: 'roygbv'
program =: }: fread '../input/day2/real'

indices =: waypoints i. program
raw =: 6 | indices - }: 0,indices

echo 'part 1: ' , ": +/ raw + 6 * raw = 0

part2 =: verb define
    dist =. dyad : '1 + 6 | (y - x) - 1'

    counts =. +/ indices =/ i. 6
    total  =. 6 * 0 { counts
    last   =. 0

    for_idx. >: i. _5 do.
        k =. idx { counts
        if. k > 0 do.
            total =. total + (last dist idx) + 6 * k - 1
            last  =. idx
        end.
    end.

    total
)

echo 'part 2: ' , ": part2 indices
