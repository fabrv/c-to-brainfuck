module ListExt = {
  @editor.completeFrom(List)
  type t<'a> = list<'a>

  let rec span = (t: t<'a>, predicate: 'a => bool) => {
    switch t {
    | list{} => (list{}, list{})
    | list{head, ...tail} if (predicate(head)) =>
      let (ys, zs) = tail->span(predicate)
      (list{head, ...ys}, zs)
    | _ => (list{}, t)
    }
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