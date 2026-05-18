open VM2

type assembleError =
  | UnknownMnemonic(string, int)
  | UnknownRegister(string, int)
  | UnresolvedLabel(string, int)
  | MissingOperand(string, int)
  | InvalidImmediate(string, int)
  | InvalidOperands(string, int)

let errorMessage = err => switch err {
| UnknownMnemonic(m, l)  => `Line ${l->Int.toString}: unknown mnemonic '${m}'`
| UnknownRegister(r, l)  => `Line ${l->Int.toString}: unknown register '${r}'`
| UnresolvedLabel(lb, l) => `Line ${l->Int.toString}: unresolved label '${lb}'`
| MissingOperand(m, l)   => `Line ${l->Int.toString}: '${m}' requires an operand`
| InvalidImmediate(v, l) => `Line ${l->Int.toString}: invalid immediate '${v}'`
| InvalidOperands(m, l)  => `Line ${l->Int.toString}: bad operands for '${m}'`
}

let parseReg = (s, lineNo) => switch s->String.trim->String.toUpperCase {
| "R0" | "A" => Ok(A)
| "R1" | "B" => Ok(B)
| "R2" | "C" => Ok(C)
| "R3" | "D" => Ok(D)
| "R4" | "E" => Ok(E)
| "IP"       => Ok(IP)
| "FP"       => Ok(FP)
| "SP"       => Ok(SP)
| other      => Error(UnknownRegister(other, lineNo))
}

let parseImmediate = (s, lineNo) => {
  let trimmed = s->String.trim
  let result = if trimmed->String.startsWith("0x") || trimmed->String.startsWith("0X") {
    trimmed->String.slice(~start=2, ~end=trimmed->String.length)->Int.fromString(~radix=16)
  } else {
    trimmed->Int.fromString
  }
  result->Option.mapOr(Error(InvalidImmediate(trimmed, lineNo)), v => Ok(v))
}

let resolveImmediate = (s, labels: Map.t<string, int>, lineNo) => {
  let trimmed = s->String.trim
  switch labels->Map.get(trimmed) {
  | Some(addr) => Ok(addr)
  | None => parseImmediate(trimmed, lineNo)
  }
}

let stripComment = line =>
  switch line->String.indexOf(";") {
  | -1 => line->String.trim
  | i  => line->String.substring(~start=0, ~end=i)->String.trim
  }

type sourceLine =
  | Blank
  | LabelDef(string)
  | Instruction(string, array<string>) // mnemonic, operands

let classifyLine = raw => {
  let line = raw->stripComment
  if line == "" {
    Blank
  } else if line->String.endsWith(":") {
    // pure label line
    LabelDef(line->String.substring(~start=0, ~end=line->String.length - 1)->String.trim)
  } else {
    // may have an inline label prefix: "loop: PUSH R0"
    let (withoutLabel, rest) = switch line->String.indexOf(":") {
    | -1 => ("", line)
    | i  =>
      // make sure what's before ':' has no spaces (i.e. it's a label, not an op)
      let before = line->String.substring(~start=0, ~end=i)->String.trim
      let after  = line->String.slice(~start=i+1, ~end=line->String.length)->String.trim
      if before->String.includes(" ") || after == "" {
        ("", line)      // not a label prefix — treat whole line as instruction
      } else {
        (before, after)
      }
    }
    let _ = withoutLabel // label on same line as instruction is handled in pass 1
    // parse mnemonic + comma-separated operands
    // Split on first whitespace to get mnemonic and the rest
    let spaceIdx = rest->String.search(%re("/\s/"))
    let (mnemonic, operandStr) = if spaceIdx == -1 {
      (rest->String.toUpperCase, "")
    } else {
      (
        rest->String.substring(~start=0, ~end=spaceIdx)->String.trim->String.toUpperCase,
        rest->String.slice(~start=spaceIdx+1, ~end=rest->String.length)->String.trim
      )
    }
    let operands = if operandStr == "" {
      []
    } else {
      operandStr->String.split(",")->Array.map(String.trim)->Array.filter(s => s != "")
    }
    Instruction(mnemonic, operands)
  }
}

let buildLabelMap = (lines: array<string>) => {
  let labels: Map.t<string, int> = Map.make()
  let instrCount = ref(0)

  lines->Array.forEach(raw => {
    let line = raw->stripComment
    if line != "" {
      if line->String.endsWith(":") {
        // Standalone label: occupies its own NOP slot
        let name = line->String.substring(~start=0, ~end=line->String.length - 1)->String.trim
        labels->Map.set(name, instrCount.contents)
        instrCount := instrCount.contents + 1
      } else {
        // check for inline label "name: MNEMONIC ..." — label points to same instruction slot
        switch line->String.indexOf(":") {
        | -1 => ()
        | i  =>
          let before = line->String.substring(~start=0, ~end=i)->String.trim
          let after  = line->String.slice(~start=i+1, ~end=line->String.length)->String.trim
          if !(before->String.includes(" ")) && after != "" {
            labels->Map.set(before, instrCount.contents)
          }
        }
        instrCount := instrCount.contents + 1
      }
    }
  })

  labels
}

let assembleInstruction = (mnemonic, operands: array<string>, labels, lineNo) => {
  // helpers scoped to this call
  let reg0 = () => switch operands->Array.get(0) {
  | None    => Error(MissingOperand(mnemonic, lineNo))
  | Some(s) => parseReg(s, lineNo)
  }

  let imm0 = () => switch operands->Array.get(0) {
  | None    => Error(MissingOperand(mnemonic, lineNo))
  | Some(s) => resolveImmediate(s, labels, lineNo)
  }

  switch mnemonic {
  | "ADD" => reg0()->Result.map(add)
  | "SUB" => reg0()->Result.map(sub)
  | "MUL" => reg0()->Result.map(mul)
  | "DIV" => reg0()->Result.map(div)
  | "MOD" => reg0()->Result.map(mod_)
  | "AND" => reg0()->Result.map(and_)
  | "OR"  => reg0()->Result.map(or_)
  | "XOR" => reg0()->Result.map(xor_)
  | "NOT" => Ok(complement)

  | "MOV" => reg0()->Result.map(mov)
  | "STO" => reg0()->Result.map(sto)

  | "LD"  => reg0()->Result.map(ld)
  | "ST"  => reg0()->Result.map(st)
  | "LDI" => imm0()->Result.map(ldi)
  | "LDO" =>
    switch (operands->Array.get(0), operands->Array.get(1)) {
    | (Some(r), Some(imm)) =>
      parseReg(r, lineNo)->Result.flatMap(rx =>
        resolveImmediate(imm, labels, lineNo)->Result.map(offset =>
          ldo(rx, offset)
        )
      )
    | _ => Error(InvalidOperands(mnemonic, lineNo))
    }

  | "SHL" => reg0()->Result.map(shiftLeft)
  | "SHR" => reg0()->Result.map(shiftRight)

  | "CMP" => reg0()->Result.map(cmp)
  | "TST" => Ok(tst())

  | "JMP"  => imm0()->Result.map(jmp)
  | "JEQ"  => imm0()->Result.map(jeq)
  | "JNE"  => imm0()->Result.map(jne)
  | "JLT"  => imm0()->Result.map(jlt)
  | "JGT"  => imm0()->Result.map(jgt)
  | "JLE"  => imm0()->Result.map(jle)
  | "JGE"  => imm0()->Result.map(jge)
  | "JMPR" => reg0()->Result.map(jmpr)

  | "CALL" => imm0()->Result.map(call)
  | "RET"  => Ok(ret)

  | "PUSH" => reg0()->Result.map(push)
  | "POP"  => reg0()->Result.map(pop)

  | "INC"  => reg0()->Result.map(regInc)
  | "DEC"  => reg0()->Result.map(regDec)

  | "NOP"  => Ok("")
  | "OUT"  => reg0()->Result.map(print)
  | "INP" => reg0()->Result.map(input)
  | "BOOL" => reg0()->Result.map(boolean)
  | "DEBUG" => Ok("#")

  | other  => Error(UnknownMnemonic(other, lineNo))
  }
}

let assemble = (source: string) => {
  let lines = source->String.split("\n")
  let labels = buildLabelMap(lines)

  let result = ref(Ok([]))
  let lineNo  = ref(0)

  lines->Array.forEach(raw => {
    lineNo := lineNo.contents + 1
    switch result.contents {
    | Error(_) => () // already failed, short-circuit
    | Ok(acc) =>
      switch classifyLine(raw) {
      | Blank => ()
      | LabelDef(_) => result := Ok(acc->Array.concat([""]))
      | Instruction(mnemonic, operands) =>
        switch assembleInstruction(mnemonic, operands, labels, lineNo.contents) {
        | Error(e) => result := Error(errorMessage(e))
        | Ok(code) => result := Ok(acc->Array.concat([code]))
        }
      }
    }
  })

  result.contents->Result.map(instructions => run(instructions))
}
