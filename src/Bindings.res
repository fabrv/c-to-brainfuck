module File = {
  type t

  @send
  external text: t => promise<string> = "text"
}

@scope("Bun")
external write: (string, string) => promise<unit> = "write"

@scope("Bun")
external file: string => File.t = "file"

@scope("Bun")
external argv: array<string> = "argv"

@scope("Bun")
external nanoseconds: () => float = "nanoseconds"