module ListExt = {
  @editor.completeFrom(List)
  type t<'a> = list<'a>

  let span = (t: t<'a>, predicate: 'a => bool) => {
    let satisfied = ref(list{})
    let remaining = ref(t)

    let continue = ref(true)
    while continue.contents {
      switch remaining.contents {
      | list{head, ...tail} if predicate(head) => {
          satisfied := list{head, ...satisfied.contents}
          remaining := tail
        }
      | _ => continue := false
      }
    }

    (satisfied.contents->List.reverse, remaining.contents)
  }
}

module ArrayExt = {
  @editor.completeFrom(Array)

  type t<'a> = array<'a>

  let toReverse: t<'a> => t<'a> = %raw("arr => arr.toReversed()")
}

module Tuple = {
  type t<'a, 'b> = ('a, 'b)
  let fst = ((first, _)) => first
  let snd = ((_, second)) => second
}