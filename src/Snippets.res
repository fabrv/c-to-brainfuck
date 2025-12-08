let int16Crawler = `
<[-]>
>[-]    Clear T0
>>[-]   Clear T1
<<<

==START OF (AL || AH)==

            START ON (AL)
[>+>>+<<<-] Copy AL to T1
>[<+>-]

>>                T1
[>+<[-]]>[<+>-]<  To Binary

<<<<              AH
[>>+>>>+<<<<<-]   Copy AH to T2
>>[<<+>>-]

>>>               T2
[>+<[-]]>[<+>-]<  To Binary

[<+>-]<           T1 || T2
[>+<[-]]>[<+>-]<


Run automata until (Or) condition is no longer met
Current location (T1)
[
  >[-]
  <<<[-]
  <

  [>>>>+>+<<<<<-]     Copy AL to T1
  >>>>>[<<<<<+>>>>>-]

  +                   Leave flag on T2

  <[                  If AL != 0 then
  >-<[-]]>[           Else        
    <<<<<<-
  >>>>>>-]

  <<[-]               Clear T1

  <<<-                Remove 1 from AL
                      Move AL and AH
  <[>>>>+<<<<-]
  >[>>>>+<<<<-]

  ==Go To new AL==
  >>>>

  ==Do OR again==
  [>+>>+<<<-] Copy AL to T1
  >[<+>-]

  >>                T1
  [>+<[-]]>[<+>-]<  To Binary

  <<<<              AH
  [>>+>>>+<<<<<-]   Copy AH to T2
  >>[<<+>>-]

  >>>               T2
  [>+<[-]]>[<+>-]<  To Binary

  [<+>-]<           T1 || T2
  [>+<[-]]>[<+>-]

  <<<<<<<<<+        Leave indicator for final return
  >>>>>>>>
]
<<<<+>>>
`