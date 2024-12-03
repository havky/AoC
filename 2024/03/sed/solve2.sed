#!/usr/bin/env -S sed -Ef

# join all lines
:join
$!N
s/\n/ /
$!bjoin

# remove everything preceeded by `don't()`
s/D/./g
s/N/./g
s/do\(\)/D/g
s/don't\(\)/N/g
s/N[^D]*//g

# safety check for not well-formed input
/mul\([0-9]+,[0-9]+\)/!bnomul
# find `mul()` and pull factors to front
s/^(.*)mul\(([0-9]+),([0-9]+)\)(.*)$/F\2 \3R_\1/

# multiply two numbers; expected format: "0*F<A> <B>R _"
:multiply1
# outer loop: Iterate over digits of second factor and multiply with first factor
#             Pad the result with 0 as needed.
#             To finish the multiplication all partial results have to be summed up,
#             however here multiple multiplications have to be added anyway, so
#             for simplicity we do all additions at the end.
# move relevant digit of second factor to front
s/^(0*F)([0-9]+) ([0-9]*)([0-9])R/\4 \2 C0 A \1\2 \3R/
:multiply2
# inner loop: Iterate over digits of first factor and multiply with relevant digit
#             of second factor.
# move relevant digit of first factor to front
s/^([0-9]) ([0-9]*)([0-9]) /\3\1 \2 /

# multiply digits
s/^([0-9]0|25|45|52|54|56|58|65|85|0[0-9]) /0 \0/
s/^(11|37|73|99) /1 \0/
s/^(12|21|26|34|43|48|62|67|76|84|89|98) /2 \0/
s/^(13|31|79|97) /3 \0/
s/^(14|22|27|38|41|46|64|69|72|83|88|96) /4 \0/
s/^(15|35|51|53|55|57|59|75|95) /5 \0/
s/^(16|23|28|32|44|49|61|66|78|82|87|94) /6 \0/
s/^(17|39|71|93) /7 \0/
s/^(18|24|29|36|42|47|63|68|74|81|86|92) /8 \0/
s/^(19|33|77|91) /9 \0/
# move carry to front
s/([^_]*)C([0-9])/\2\1C /
# add carry to multiplication result (and potentially get remainder carry)
s/^(00)/00/
s/^(01|10)/10/
s/^(02|20|11)/20/
s/^(03|30|12|21)/30/
s/^(04|40|13|31|22)/40/
s/^(05|50|14|41|23|32)/50/
s/^(06|60|15|51|24|42|33)/60/
s/^(07|70|16|61|25|52|34|43)/70/
s/^(08|80|17|71|26|62|35|53|44)/80/
s/^(09|90|18|81|27|72|36|63|45|54)/90/
s/^(19|91|28|82|37|73|46|64|55)/01/
s/^(29|92|38|83|47|74|56|65)/11/
s/^(39|93|48|84|57|75|66)/21/
s/^(49|94|58|85|67|76)/31/
s/^(59|95|68|86|77)/41/
s/^(69|96|78|87)/51/
s/^(79|97|88)/61/
s/^(89|98)/71/
s/^(99)/81/

# prepend result digit to accumulator
s/([0-9])([^_]*)A/\2A\1/
# store remainder carry
s/([0-9]) ([^_]*)C /\2C\1/

# calculate new carry
s/^([0-1][0-9]|[0-9][0-1]|22|23|32|24|42|33)/0 \0/
s/^(25|52|26|62|27|72|28|82|29|92|34|43|35|53|36|63|44)/1 \0/
s/^(37|73|38|83|39|93|45|54|46|64|47|74|55)/2 \0/
s/^(48|84|49|94|56|65|57|75|66)/3 \0/
s/^(58|85|59|95|67|76|68|86|77)/4 \0/
s/^(69|96|78|87)/5 \0/
s/^(79|97|88)/6 \0/
s/^(89|98)/7 \0/
s/^(99)/8 \0/
# move remainder carry to front
s/([^_]*)C([0-9])/\2\1C /
# add remainder carry to new carry
s/^(00)/0/
s/^(01|10)/1/
s/^(02|11)/2/
s/^(03|12)/3/
s/^(04|13)/4/
s/^(05|14)/5/
s/^(06|15)/6/
s/^(07|16)/7/
s/^(08|17)/8/
s/^(18)/9/
# store new carry and clear processed digit of factor 1
s/^([0-9]) [0-9]([^_]*)C /\2C\1/

# first factor fully processed -> terminate inner loop
/^[0-9] *C/bmultiply2end
bmultiply2

:multiply2end
# add partial result to results list padded with 0 and setup next iteration
s/[^_]*C([0-9]) A([0-9]*) (0*)F([0-9 ]*)R/0\3F\4R\1\2\3 /

# second factor fully processed -> terminate outer loop
/^[^_]* R/bmultiply1end
bmultiply1

:multiply1end
# no more `mul()` in input -> terminate multiplications
/mul\([0-9]+,[0-9]+\)/!bmultiplyend
# find `mul()` and pull factors to front
s/[^R]*R([^_]*)_(.*)mul\(([0-9]+),([0-9]+)\).*/F\3 \4R\1_\2/
bmultiply1

:multiplyend
# prepare results list for addition
s/^[^R]*R([0-9 ]*) _.*$/\1/
s/ 0*/ /g
s/^0*//
s/($| )/N/g

# sum all whitespace separated numbers
:loop
# only one number left -> we're done
s/^([0-9]*)N$/\1/
/^[0-9]*$/bend
# mark next number for addition
s/N/ /
# add both numbers together
:add
# preprocessing: takes two space-seperated numbers and initializes carry and result
s/^([0-9]*) ([0-9]*)N/z\1 \2 0 N/

# start single addition step: move least significant digit of both summands and
#                             carry to front
s/^z([0-9]*)([0-9]) ([0-9]*)([0-9]) ([0,1]) ([0-9]*)N/a\2\4\5 \1 \3 \6N/

# add to digits and get new carry
s/^a(00)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c0\2 0 \3N/
s/^a(01|10)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c1\2 0 \3N/
s/^a(02|20|11)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c2\2 0 \3N/
s/^a(03|30|12|21)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c3\2 0 \3N/
s/^a(04|40|13|31|22)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c4\2 0 \3N/
s/^a(05|50|14|41|23|32)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c5\2 0 \3N/
s/^a(06|60|15|51|24|42|33)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c6\2 0 \3N/
s/^a(07|70|16|61|25|52|34|43)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c7\2 0 \3N/
s/^a(08|80|17|71|26|62|35|53|44)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c8\2 0 \3N/
s/^a(09|90|18|81|27|72|36|63|45|54)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c9\2 0 \3N/
s/^a(19|91|28|82|37|73|46|64|55)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c0\2 1 \3N/
s/^a(29|92|38|83|47|74|56|65)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c1\2 1 \3N/
s/^a(39|93|48|84|57|75|66)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c2\2 1 \3N/
s/^a(49|94|58|85|67|76)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c3\2 1 \3N/
s/^a(59|95|68|86|77)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c4\2 1 \3N/
s/^a(69|96|78|87)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c5\2 1 \3N/
s/^a(79|97|88)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c6\2 1 \3N/
s/^a(89|98)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c7\2 1 \3N/
s/^a(99)([0,1] [0-9]* [0-9]*) ([0-9]*)N/c8\2 1 \3N/
# add carry and potentially set new carry
s/^c(00) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 0\4N/
s/^c(10|01) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 1\4N/
s/^c(20|11) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 2\4N/
s/^c(30|21) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 3\4N/
s/^c(40|31) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 4\4N/
s/^c(50|41) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 5\4N/
s/^c(60|51) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 6\4N/
s/^c(70|61) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 7\4N/
s/^c(80|71) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 8\4N/
s/^c(90|81) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 \3 9\4N/
s/^c(91) ([0-9]* [0-9]*) ([0,1]) ([0-9]*)N/z\2 1 0\4N/

# if only one summand is left but carry is still set simply set up another addition
s/^z([0-9]*)([0-9])  1 ([0-9]*)N/a\210 \1  \3N/
s/^z ([0-9]*)([0-9]) 1 ([0-9]*)N/a\210  \1 \3N/

# postprocessing: if only one carry left, simply prepend it
s/^z([0-9]+)  0 ([0-9]*)N/\1\2N/
s/^z ([0-9]+) 0 ([0-9]*)N/\1\2N/
# postprocessing: if no summand is left, prepend carry if set
s/^z  0 ([0-9]*)N/\1N/
s/^z  1 ([0-9]*)N/1\1N/

/^[0-9]*N/baddend
badd
:addend
bloop

:nomul
s/.*/0/
bend

:end
