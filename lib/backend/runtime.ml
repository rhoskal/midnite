type helper =
  | Div
  | Mod
  | Pow
  | To_int
  | Round
  | Float_to_string
  | Equal
  | Empty
  | Cons
  | List
  | Append
  | Length
  | Offset
  | Take
  | Drop
  | Split
  | Space
  | Trim_start
  | Trim_end
  | Is_int
  | Is_float
  | Compare
  | Perform
  | Retry_io
  | Line_reader
  | Write_line
  | File_request
  | File_list
  | File_read
  | File_write

let all =
  [
    Div; Mod; Pow; To_int; Round; Float_to_string; Equal; Empty; Cons; List;
    Append; Length; Offset; Take; Drop; Split; Space; Trim_start; Trim_end;
    Is_int; Is_float; Compare; Perform; Retry_io; Line_reader; Write_line;
    File_request; File_list; File_read; File_write;
  ]
[@@ocamlformat "disable"]

let name helper =
  match helper with
  | Div -> "$div"
  | Mod -> "$mod"
  | Pow -> "$pow"
  | To_int -> "$int"
  | Round -> "$round"
  | Float_to_string -> "$float_to_string"
  | Equal -> "$equal"
  | Empty -> "$empty"
  | Cons -> "$cons"
  | List -> "$list"
  | Append -> "$append"
  | Length -> "$length"
  | Offset -> "$offset"
  | Take -> "$take"
  | Drop -> "$drop"
  | Split -> "$split"
  | Space -> "$space"
  | Trim_start -> "$trim_start"
  | Trim_end -> "$trim_end"
  | Is_int -> "$is_int"
  | Is_float -> "$is_float"
  | Compare -> "$compare"
  | Perform -> "$perform"
  | Retry_io -> "$retry_io"
  | Line_reader -> "$line_reader"
  | Write_line -> "$write_line"
  | File_request -> "$file_request"
  | File_list -> "$file_list"
  | File_read -> "$file_read"
  | File_write -> "$file_write"

let requires helper =
  match helper with
  | Round -> [ To_int ]
  | List -> [ Empty; Cons ]
  | Append -> [ Cons ]
  | Take | Drop -> [ Offset ]
  | Split -> [ List ]
  | Trim_start | Trim_end -> [ Space ]
  | Line_reader | Write_line -> [ Retry_io ]
  | File_list -> [ File_request; List ]
  | File_read | File_write -> [ File_request ]
  | File_request | Div | Mod | Pow | To_int | Float_to_string | Equal | Empty
  | Cons | Length | Offset | Space | Is_int | Is_float | Compare | Perform
  | Retry_io ->
      []

let source helper =
  match helper with
  | Div ->
      (* The division is rounded before [Math.floor] sees it, but that never
         changes the answer: the quotient of two whole numbers that JavaScript
         holds exactly is either whole or too far from a whole number to be
         rounded onto one. *)
      {|function $div(a, b) {
  if (b === 0) {
    throw new Error("division by zero");
  }
  return Math.floor(a / b);
}
|}
  | Mod ->
      (* [a - b * $div(a, b)] could leave the range of exact whole numbers
         along the way. Adjusting JavaScript's remainder, which takes the sign
         of [a], cannot. *)
      {|function $mod(a, b) {
  if (b === 0) {
    throw new Error("mod by zero");
  }
  const remainder = a % b;
  if (remainder !== 0 && (remainder < 0) !== (b < 0)) {
    return remainder + b;
  }
  return remainder;
}
|}
  | Pow ->
      (* [base ** exponent] is not required to be exact, even when the result
         is a whole number. Repeated multiplication is. *)
      {|function $pow(base, exponent) {
  if (exponent < 0) {
    throw new Error("negative exponent");
  }
  let result = 1;
  let factor = base;
  let remaining = exponent;
  while (remaining > 0) {
    if (remaining % 2 === 1) {
      result *= factor;
    }
    factor *= factor;
    remaining = Math.floor(remaining / 2);
  }
  return result;
}
|}
  | To_int ->
      {|function $int(value) {
  if (!Number.isSafeInteger(value)) {
    throw new Error("cannot convert " + value + " to an Int");
  }
  return value;
}
|}
  | Round ->
      (* [Math.round] rounds halves up, so [-2.5] would become [-2]. *)
      {|function $round(value) {
  return $int(value < 0 ? -Math.round(-value) : Math.round(value));
}
|}
  | Float_to_string ->
      (* The shortest digits that read back as the same number, which is what
         [String] gives, and a [.0] after a whole number so that the text
         reads as a Float. A number in exponent form is left as it is. *)
      {|function $float_to_string(value) {
  const text = String(value);
  return Number.isInteger(value) && !text.includes("e") ? text + ".0" : text;
}
|}
  | Equal ->
      (* The two values have the same type, so they are both numbers, both
         booleans, both strings, or both built by constructors of one type.
         Two values that are one object are still taken apart: a [NaN] inside
         is not equal to itself, and whether two values share an object must
         not show.

         Every part but the last is compared by a call, and the last by going
         round the loop again. A list holds the rest of itself in its last
         part, so comparing two lists takes no more stack for a long one than
         for a short one. *)
      {|function $equal(a, b) {
  while (typeof a === "object") {
    if (a.$ !== b.$) {
      return false;
    }
    let last = "$";
    for (const key in a) {
      if (last !== "$" && !$equal(a[last], b[last])) {
        return false;
      }
      last = key;
    }
    if (last === "$") {
      return true;
    }
    a = a[last];
    b = b[last];
  }
  return a === b;
}
|}
  | Empty ->
      (* A list is built the way a value of a declared type is: the empty list
         is a constructor without data, [[]], and a list with a first element
         is a constructor, [::], that carries the element and the rest. *)
      {|const $empty = { $: "[]" };
|}
  | Cons ->
      {|function $cons(first, rest) {
  return { $: "::", $0: first, $1: rest };
}
|}
  | List ->
      (* Built from the last element back, in a loop: a literal can be long. *)
      {|function $list(elements) {
  let list = $empty;
  for (let index = elements.length - 1; index >= 0; index--) {
    list = $cons(elements[index], list);
  }
  return list;
}
|}
  | Append ->
      (* The left list is copied in front of the right one, which is shared.
         Both loops take the same stack whatever the length. *)
      {|function $append(left, right) {
  const elements = [];
  for (let rest = left; rest.$ === "::"; rest = rest.$1) {
    elements.push(rest.$0);
  }
  let list = right;
  for (let index = elements.length - 1; index >= 0; index--) {
    list = $cons(elements[index], list);
  }
  return list;
}
|}
  | Length ->
      (* JavaScript's [length] counts units of UTF-16, and a character from
         [10000] up takes two. Walking a String with [for … of] goes character
         by character. *)
      {|function $length(text) {
  let count = 0;
  for (const _ of text) {
    count++;
  }
  return count;
}
|}
  | Offset ->
      (* A String has no more characters than units, so a [count] that is not
         below its [length] reaches the end without a walk. *)
      {|function $offset(text, count) {
  if (count >= text.length) {
    return text.length;
  }
  let offset = 0;
  for (const char of text) {
    if (count <= 0) {
      break;
    }
    offset += char.length;
    count--;
  }
  return offset;
}
|}
  | Take ->
      {|function $take(text, count) {
  return text.slice(0, $offset(text, count));
}
|}
  | Drop ->
      {|function $drop(text, count) {
  return text.slice($offset(text, count));
}
|}
  | Split ->
      (* JavaScript's own [split] finds a separator where it would be found by
         characters, since neither String holds half of one. The empty
         separator is the exception: JavaScript cuts between two units there
         and leaves out the two ends, and Midnite finds it before every
         character and at the end. Spreading a String goes character by
         character. *)
      {|function $split(text, separator) {
  return $list(separator === "" ? ["", ...text, ""] : text.split(separator));
}
|}
  | Space ->
      (* The 25 characters that are white space in Midnite, which are the ones
         that [Char.whitespace?] says. Each is one unit of UTF-16. JavaScript's
         own [trim] goes by another list. *)
      {|function $space(unit) {
  return unit <= 255
    ? (9 <= unit && unit <= 13) || unit === 32 || unit === 133 || unit === 160
    : unit === 5760 || (8192 <= unit && unit <= 8202) || unit === 8232 || unit === 8233 || unit === 8239 || unit === 8287 || unit === 12288;
}
|}
  | Trim_start ->
      {|function $trim_start(text) {
  let start = 0;
  while (start < text.length && $space(text.charCodeAt(start))) {
    start++;
  }
  return text.slice(start);
}
|}
  | Trim_end ->
      {|function $trim_end(text) {
  let end = text.length;
  while (end > 0 && $space(text.charCodeAt(end - 1))) {
    end--;
  }
  return text.slice(0, end);
}
|}
  | Is_int ->
      (* JavaScript's own [Number] reads [""], [" 12 "] and ["0x10"] as numbers,
         so the text is checked first. A number beyond 2^53 - 1 is not exact,
         and rounding never brings one back under it. *)
      {|function $is_int(text) {
  return /^-?[0-9]+$/.test(text) && Number.isSafeInteger(Number(text));
}
|}
  | Is_float ->
      (* [Number] gives an infinity for a number beyond the largest Float. *)
      {|function $is_float(text) {
  return /^-?[0-9]+(\.[0-9]+)?([eE][+-]?[0-9]+)?$/.test(text) && Number.isFinite(Number(text));
}
|}
  | Compare ->
      (* Two numbers, or two strings. A [NaN] comes neither before nor after
         anything and is not equal to it, and the answer is then a [NaN] too,
         which is neither below zero nor above it nor zero.

         Two strings are walked to the first unit in which they differ. Where
         that unit starts a character, [codePointAt] reads the whole character,
         and where it is the second half of one, the first halves were the
         same, so the halves are in the order of the characters. *)
      {|function $compare(a, b) {
  if (typeof a !== "string") {
    return a < b ? -1 : a > b ? 1 : a === b ? 0 : NaN;
  }
  const length = Math.min(a.length, b.length);
  for (let index = 0; index < length; index++) {
    if (a.charCodeAt(index) !== b.charCodeAt(index)) {
      return a.codePointAt(index) - b.codePointAt(index);
    }
  }
  return a.length - b.length;
}
|}
  | Perform ->
      (* The group is handled as a whole. Its branches run outside the
         answering frame, even when the search passed other frames first. *)
      {|function $perform(handlers, group, operation, ...args) {
  for (let frame = handlers; frame; frame = frame.parent) {
    if (Object.hasOwn(frame.groups, group)) {
      const answer = frame.groups[group][operation];
      return answer(...args, frame.parent);
    }
  }
  throw new Error("no handler for effect group `" + group + "`");
}
|}
  | Retry_io ->
      (* Node can put a pipe in nonblocking mode. A full pipe is not a
         failed write. Sleep briefly on the worker instead of spinning. *)
      {|const $pause = new Int32Array(new SharedArrayBuffer(4));

function $retry_io(error) {
  if (error.code === "EAGAIN" || error.code === "EWOULDBLOCK") {
    Atomics.wait($pause, 0, 0, 1);
    return true;
  }
  return error.code === "EINTR";
}
|}
  | Line_reader ->
      (* Keep read-ahead in the handler. Split at LF before decoding: a read
         can finish inside a character or deliver several lines at once, and
         a bad line must not lose the next one. [ignoreBOM] keeps U+FEFF as
         data even at the start of a line. *)
      {|function $line_reader() {
  const utf8 = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });
  const buffer = Buffer.alloc(8192);
  let unread = buffer.subarray(0, 0);
  return () => {
    const parts = [];
    let newline = false;
    while (true) {
      if (unread.length === 0) {
        let count;
        try {
          count = $fs.readSync(0, buffer, 0, buffer.length, null);
        } catch (error) {
          if ($retry_io(error)) {
            continue;
          }
          if (error.syscall !== "read") {
            throw error;
          }
          return $Result.Err($Console.ReadFailed);
        }
        if (count === 0) {
          if (parts.length === 0) {
            return $Result.Err($Console.EndOfInput);
          }
          break;
        }
        unread = buffer.subarray(0, count);
      }
      const end = unread.indexOf(10);
      if (end !== -1) {
        parts.push(unread.subarray(0, end));
        unread = unread.subarray(end + 1);
        newline = true;
        break;
      }
      parts.push(Buffer.from(unread));
      unread = buffer.subarray(0, 0);
    }
    let bytes = parts.length === 1 ? parts[0] : Buffer.concat(parts);
    if (newline && bytes[bytes.length - 1] === 13) {
      bytes = bytes.subarray(0, -1);
    }
    try {
      return $Result.Ok(utf8.decode(bytes));
    } catch (error) {
      if (error.code !== "ERR_ENCODING_INVALID_ENCODED_DATA") {
        throw error;
      }
      return $Result.Err($Console.InvalidUtf8);
    }
  };
}
|}
  | Write_line ->
      (* The worker's console forwards a message to another thread. Instead
         write to the descriptor so the caller gets the answer before it goes
         on. Keep the byte offset: a partial write can split a character. *)
      {|function $write_line(text) {
  const bytes = Buffer.from(text + "\n");
  let offset = 0;
  while (offset < bytes.length) {
    try {
      const written = $fs.writeSync(1, bytes, offset, bytes.length - offset);
      if (written === 0) {
        return $Result.Err($Console.WriteFailed);
      }
      offset += written;
    } catch (error) {
      if ($retry_io(error)) {
        continue;
      }
      if (error.code === "EPIPE" || error.code === "EBADF") {
        return $Result.Err($Console.OutputClosed);
      }
      if (error.syscall !== "write") {
        throw error;
      }
      return $Result.Err($Console.WriteFailed);
    }
  }
  return $Result.Ok($Unit.Unit);
}
|}
  | File_request ->
      (* [File_host] in the command holds the grants. Only the descriptor of
         a private blocking socket comes to the runner. The lengths are in
         bytes; a path may contain a newline, and contents may include NUL. *)
      {|function $file_request(operation, path, contents, decode) {
  const fd = $worker.workerData;
  if (!Number.isInteger(fd) || fd < 3) {
    return $Result.Err($File.Denied(path));
  }
  const name = Buffer.from(path);
  const data = Buffer.from(contents);
  const header = Buffer.alloc(9);
  header[0] = operation.charCodeAt(0);
  header.writeUInt32BE(name.length, 1);
  header.writeUInt32BE(data.length, 5);
  $fs.writeFileSync(fd, header);
  $fs.writeFileSync(fd, name);
  $fs.writeFileSync(fd, data);

  function receive(length) {
    const bytes = Buffer.alloc(length);
    let offset = 0;
    while (offset < length) {
      const n = $fs.readSync(fd, bytes, offset, length - offset, null);
      if (n === 0) {
        throw new Error("the file host stopped responding");
      }
      offset += n;
    }
    return bytes;
  }
  const length = receive(4).readInt32BE(0);
  const text = receive(Math.abs(length)).toString("utf8");
  if (length < 0) {
    return $Result.Err($File[text](path));
  }
  return $Result.Ok(decode(text));
}
|}
  | File_list ->
      {|function $file_list(directory) {
  return $file_request("L", directory, "", names =>
    $list(names === "" ? [] : names.split("\0")));
}
|}
  | File_read ->
      {|function $file_read(path) {
  return $file_request("R", path, "", text => text);
}
|}
  | File_write ->
      {|function $file_write(path, contents) {
  return $file_request("W", path, contents, () => $Unit.Unit);
}
|}
