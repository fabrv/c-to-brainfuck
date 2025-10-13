export function memdump(mem, index) {
  let output = '';

  let red = (str) => `\x1b[31m${str}\x1b[0m`;
  let green = (str) => `\x1b[32m${str}\x1b[0m`;

  console.log(`Pointer at index: ${index}`);
  for (let i = 0; i < mem.length; i++) {
    if (i % 8 === 0) {
      output += '\n';
    }
    if (i === index) {
      let str = `|[${mem[i] ?? 0}]`
      let val = i < 16 ? red(str) : (i >= 16 && i < 24) ? green(str) : str;
      output += val;
    } else {
      let str = `| ${mem[i] ?? 0} `;
      let val = i < 16 ? red(str) : (i >= 16 && i < 24) ? green(str) : str;
      output += val;
    }
  }
  console.log(output);
}

export function debug(mem, index) {
  memdump(mem, index);
  prompt('');
}