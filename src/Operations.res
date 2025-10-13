let backward = steps => "<"->String.repeat(steps)
let forward = steps => ">"->String.repeat(steps)
let inc = amount => "+"->String.repeat(amount)
let dec = amoount => "-"->String.repeat(amoount)

let move = steps => switch steps {
| s if (s > 0) => forward(steps)
| s if (s < 0) => backward(steps * -1)
| _ => ""
}

let modify = amount => switch amount {
| s if (s > 0) => inc(amount)
| s if (s < 0) => dec(amount * -1)
| _ => ""
}

let print = "."
let read = ","
let debug = "#"
let clearCell = "[-]"

let loop = innerCode => `[${innerCode->Array.join("")}]` 