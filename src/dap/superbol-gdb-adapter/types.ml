(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*                                                                        *)
(*  Copyright (c) 2026 OCamlPro SAS                                       *)
(*                                                                        *)
(*  All rights reserved.                                                  *)
(*  This source code is licensed under the MIT license found in the       *)
(*  LICENSE.md file in the root directory of this source tree.            *)
(*                                                                        *)
(*                                                                        *)
(**************************************************************************)

module Int_map = Map.Make (Int)
module Str_map = Map.Make (String)
module Str_set = Set.Make (String)

module Log = struct
  let error _ : unit = ()
  let debug _ : unit = ()
  let info _ : unit = ()
end

module Vscode = struct
  type window

  module Window = struct
    let create_terminal ~name:_ () : window = assert false
  end

  module Terminal = struct
    let send_text (_t : window) ~text:_ () : unit = assert false
    let show (_t : window) () : unit = assert false
    let dispose (_t : window) : unit = assert false
  end
end

(* FIXME: remove NODE *)
module Node = struct
  module Events = struct
    module Event_emitter = struct
      type t = unit

      let create () = ()
      let emit _ ~event_name:_ ~args:_ : unit = ()
      let on _ ~event_name:_ ~listener:_ : unit = ()
      let once _ ~event_name:_ ~listener:_ : unit = ()
    end
  end
end

module Gdb_tty = struct
  type t =
    | Bool of bool
    | String of string
    (* vscode, xterm, gnome-terminal, xfce4-terminal, konsole, external *)
    | Other of unit
end

module Symbol = struct
  type t = { line : int; name : string; type_ : string; description : string }
end

module File_symbols = struct
  type t = { filename : string; fullname : string; symbols : Symbol.t list }
end

module Cob_flag = struct
  type t =
    | UNKNOWN of int
    | HAVE_SIGN
    | SIGN_SEPARATE
    | SIGN_LEADING
    | BLANK_ZERO
    | JUSTIFIED
    | BINARY_SWAP
    | REAL_BINARY
    | IS_POINTER
    | NO_SIGN_NIBBLE
    | IS_FP
    | REAL_SIGN
    | BINARY_TRUNC
    | CONSTANT

  let max_flag = 0x1000

  let of_int i =
    match i with
    | 0x0001 -> HAVE_SIGN
    | 0x0002 -> SIGN_SEPARATE
    | 0x0004 -> SIGN_LEADING
    | 0x0008 -> BLANK_ZERO
    | 0x0010 -> JUSTIFIED
    | 0x0020 -> BINARY_SWAP
    | 0x0040 -> REAL_BINARY
    | 0x0080 -> IS_POINTER
    | 0x0100 -> NO_SIGN_NIBBLE
    | 0x0200 -> IS_FP
    | 0x0400 -> REAL_SIGN
    | 0x0800 -> BINARY_TRUNC
    | 0x1000 -> CONSTANT
    | _ -> UNKNOWN i

  module Set = struct
    include Set.Make (struct
        type nonrec t = t

        let compare = Stdlib.compare
      end)

    let of_int i =
      let rec loop flags i' =
        if i' > max_flag then flags
        else
          let flags = if i land i' = 0 then flags else add (of_int i') flags in
          loop flags (i' * 2)
      in
      loop empty 1
  end
end

module Variable_detail = struct
  type t = { type_ : string; name : string; value : string }
end

module Numeric_value_parser = struct
  let encode_sign value flags negative =
    if Cob_flag.Set.mem HAVE_SIGN flags then
      if Cob_flag.Set.mem SIGN_SEPARATE flags then
        let sign = if negative then "-" else "+" in
        if Cob_flag.Set.mem SIGN_LEADING flags then sign ^ value
        else (* SIGN TRAILING *) value ^ sign
      else if
        (* SIGN NON-SEPARATE *)
        negative
      then
        let sign_pos, start, end_, leading =
          if Cob_flag.Set.mem SIGN_LEADING flags then (0, 1, 0, true)
          else (* SIGN TRAILING *) (String.length value - 1, 0, 1, false)
        in
        let digit = value.[sign_pos] in
        (* TODO: handle EBCDIC sign *)
        let c = Char.chr (Char.code 'p' + Char.code digit - Char.code '0') in
        let value = Util.string_sub value start end_ in
        let value =
          if leading then Printf.sprintf "%c%s" c value
          else Printf.sprintf "%s%c" value c
        in
        value
      else value
    else value

  (* Converts a numeric display value (for instance 123.456) to its internal
     representation (for instance 1234) according to field size & scale *)
  let format value field_size scale flags =
    let len = String.length value in
    if len <= 0 then "0"
    else
      let negative, value =
        if value.[0] = '-' then (true, Util.string_sub_to_end value 1)
        else if value.[0] = '+' then (false, Util.string_sub_to_end value 1)
        else (false, value)
      in
      let integer, decimals =
        match String.split_on_char '.' value with
        | integer :: decimals :: _ -> (integer, decimals)
        | integer :: [] -> (integer, "")
        | [] -> assert false (* never empty *)
      in
      let value =
        if scale < 0 then
          String.sub integer 0 (max 0 (String.length integer + scale))
        else if scale > 0 then integer ^ String.sub decimals 0 scale
        else integer
      in
      let signed = Cob_flag.Set.mem HAVE_SIGN flags in
      let sep_sign = signed && Cob_flag.Set.mem SIGN_SEPARATE flags in
      let digits = if sep_sign then field_size - 1 else field_size in
      let diff = digits - String.length value in
      let value =
        if diff > 0 then String.make diff '0' ^ value
        else if diff < 0 then Util.string_sub_to_end value (abs diff)
        else value
      in
      encode_sign value flags negative

  let extract_sign value flags =
    if Cob_flag.Set.mem HAVE_SIGN flags then
      if Cob_flag.Set.mem SIGN_SEPARATE flags then
        let sign_pos, start, end_ =
          if Cob_flag.Set.mem SIGN_LEADING flags then (0, 1, 0)
          else (* SIGN TRAILING *) (String.length value - 1, 0, 1)
        in
        ( (if value.[sign_pos] = '-' then "-" else ""),
          Util.string_sub value start end_ )
      else (* SIGN NON-SEPARATE *)
        let sign_pos, start, end_, leading =
          if Cob_flag.Set.mem SIGN_LEADING flags then (0, 1, 0, true)
          else (* SIGN TRAILING *) (String.length value - 1, 0, 1, false)
        in
        let sign = value.[sign_pos] in
        (* TODO: handle EBCDIC sign *)
        if sign >= 'p' then
          let c = Char.chr (Char.code '0' + Char.code sign - Char.code 'p') in
          let value = Util.string_sub value start end_ in
          let value =
            if leading then Printf.sprintf "%c%s" c value
            else Printf.sprintf "%s%c" value c
          in
          ("-", value)
        else ("", value)
    else ("", value)

  (* Converts a numeric display value from its internal representation (for
     instance 1234p) to its human-readble equivalent (for instance -12.340) *)
  (* NOTE: seems the quotes are always present *)
  let parse value field_size scale flags =
    let len = String.length value in
    if len > 0 && value.[0] = '"' && field_size > 0 then
      let value = Util.string_sub value 1 1 in
      let sign, value = extract_sign value flags in
      let len = String.length value in
      let prefix = if len < scale then String.make (scale - len) '0' else "" in
      let suffix = if scale < 0 then String.make (-scale) '0' else "" in
      let value = prefix ^ value ^ suffix in
      let len = String.length value in
      let integer = Util.string_sub value 0 (abs scale) in
      let decimal = Util.string_sub value (len - abs scale) 0 in
      if decimal = "" then sign ^ integer else sign ^ integer ^ "." ^ decimal
    else value
end

module Smart_buffer = struct
  type t = { mutable data : Bytes.t; mutable start : int; mutable end_ : int }

  let create ?(size = 4096) () =
    { data = Bytes.create size; start = 0; end_ = 0 }

  let ensure_capacity b n =
    let free = Bytes.length b.data - b.end_ in
    if free < n then (
      let used = b.end_ - b.start in
      if n < b.start && b.start > Bytes.length b.data / 2 then
        Bytes.blit b.data b.start b.data 0 used
      else begin
        let new_len = max (Bytes.length b.data * 2) (used + n) in
        let new_buf = Bytes.create new_len in
        Bytes.blit b.data b.start new_buf 0 used;
        b.data <- new_buf
      end;
      b.start <- 0;
      b.end_ <- used)

  let append b s =
    let n = String.length s in
    ensure_capacity b n;
    Bytes.blit_string s 0 b.data b.end_ n;
    b.end_ <- b.end_ + n

  let rec foreach_line b f =
    match Bytes.index_from_opt b.data b.start '\n' with
    | Some i when i < b.end_ ->
        let line_start = b.start in
        let line_len = i - line_start in
        f b.data line_start line_len;
        b.start <- i + 1;
        foreach_line b f
    | _ -> ()
end

module Breakpoint = struct
  type location =
    | FileLine of { file : string; line : int }
    | Function of string

  type t = {
    location : location;
    condition : string option;
    count_condition : string option;
  }

  module Map = Map.Make (struct
      type nonrec t = t

      let compare = Stdlib.compare
    end)

  module Set = Set.Make (struct
      type nonrec t = t

      let compare = Stdlib.compare
    end)
end

module Variable_type = struct
  type t =
    | UNKNOWN
    | GROUP
    | BOOLEAN
    | NUMERIC_DISPLAY
    | NUMERIC_BINARY
    | NUMERIC_PACKED
    | NUMERIC_FLOAT
    | NUMERIC_DOUBLE
    | NUMERIC_L_DOUBLE
    | NUMERIC_FP_DEC64
    | NUMERIC_FP_DEC128
    | NUMERIC_FP_BIN32
    | NUMERIC_FP_BIN64
    | NUMERIC_FP_BIN128
    | NUMERIC_COMP5
    | NUMERIC_EDITED
    | ALNUM
    | ALPHANUMERIC
    | ALPHANUMERIC_ALL
    | ALPHANUMERIC_EDITED
    | NATIONAL
    | NATIONAL_EDITED
    | INTEGER
    | BIT (* internal use *)
    | POINTER (* internal use *)

  let of_int i =
    match i with
    | 0x00 -> UNKNOWN
    | 0x01 -> GROUP
    | 0x02 -> BOOLEAN
    | 0x10 -> NUMERIC_DISPLAY
    | 0x11 -> NUMERIC_BINARY
    | 0x12 -> NUMERIC_PACKED
    | 0x13 -> NUMERIC_FLOAT
    | 0x14 -> NUMERIC_DOUBLE
    | 0x15 -> NUMERIC_L_DOUBLE
    | 0x16 -> NUMERIC_FP_DEC64
    | 0x17 -> NUMERIC_FP_DEC128
    | 0x18 -> NUMERIC_FP_BIN32
    | 0x19 -> NUMERIC_FP_BIN64
    | 0x1A -> NUMERIC_FP_BIN128
    | 0x1B -> NUMERIC_COMP5
    | 0x24 -> NUMERIC_EDITED
    | 0x20 -> ALNUM
    | 0x21 -> ALPHANUMERIC
    | 0x22 -> ALPHANUMERIC_ALL
    | 0x23 -> ALPHANUMERIC_EDITED
    | 0x40 -> NATIONAL
    | 0x41 -> NATIONAL_EDITED
    | _ -> UNKNOWN

  let of_string s =
    match s with "cob_u8_t" -> GROUP | "int" -> INTEGER | _ -> UNKNOWN

  let to_string t =
    match t with
    | UNKNOWN -> "unknown"
    | GROUP -> "group"
    | BOOLEAN -> "boolean"
    | NUMERIC_DISPLAY -> "numeric display"
    | NUMERIC_BINARY -> "numeric binary"
    | NUMERIC_PACKED -> "numeric packed"
    | NUMERIC_FLOAT -> "numeric float"
    | NUMERIC_DOUBLE -> "numeric double"
    | NUMERIC_L_DOUBLE -> "numeric long double"
    | NUMERIC_FP_DEC64 -> "numeric fpdec64"
    | NUMERIC_FP_DEC128 -> "numeric fpdec128"
    | NUMERIC_FP_BIN32 -> "numeric fpbin32"
    | NUMERIC_FP_BIN64 -> "numeric fpbin64"
    | NUMERIC_FP_BIN128 -> "numeric fpbin128"
    | NUMERIC_COMP5 -> "numeric comp5"
    | NUMERIC_EDITED -> "numeric edited"
    | ALNUM -> "alnum"
    | ALPHANUMERIC -> "alphanumeric"
    | ALPHANUMERIC_ALL -> "alphanumeric all"
    | ALPHANUMERIC_EDITED -> "alphanumeric edited"
    | NATIONAL -> "national"
    | NATIONAL_EDITED -> "national edited"
    | INTEGER -> "integer"
    | BIT -> "bit"
    | POINTER -> "pointer"
end

module Alphanumeric_value_parser = struct
  (* Converts an alphanumeric display value to its internal representation
     according to field size *)
  let format value field_size =
    let len = String.length value in
    if len <= 0 then ""
    else
      let start = if value.[0] = '"' then 1 else 0 in
      let end_ = if value.[len - 1] = '"' then 1 else 0 in
      let value = Util.string_sub value start end_ in
      let len = String.length value in
      let diff = field_size - len in
      if diff > 0 then value ^ String.make diff ' '
      else if diff < 0 then String.sub value 0 field_size
      else value

  (* Converts an alphanumeric display value from its internal representation
     to its human-readable equivalent. This just amounts to trimming the
     string and ensuring it is between quotes. *)
  let parse value field_size =
    let len = String.length value in
    let start, size =
      if len > 0 && value.[0] = '"' && field_size > 0 then
        (1, min field_size (len - 2))
      else (0, min field_size len)
    in
    (* TODO: this is what the original code does, but we
       might not want to trim, at least on the right side... *)
    "\"" ^ String.trim (String.sub value start size) ^ "\""
end

module Cobol_field_data_parser = struct
  let re_repeat_time =
    Str.regexp_case_fold
      {|\("\,[ 	]\|^\)'\([ 	]\|0\)'[ 	]\<repeats[ 	]\([0-9]+\)[ 	]times\>|}

  (* NOTE: this is not specific to filelds *)
  let parse_repeat value =
    if Util.matches re_repeat_time value then
      let size = Util.group_int value 3 in
      let char = (Util.group value 2).[0] in
      let repl = String.make size char ^ "\"" in
      let value = Str.replace_first re_repeat_time repl value in
      if value.[0] = '"' then Some value else Some ("\"" ^ value)
    else Some value

  (* Depending on how value is obtained, it can look like this:
       0x5555555884c0 <b_17> "042"
       0x55555558b690 <b_18> ' ' <repeats 200 times>...
       0x5555555884c0 "042"
       0x55555558b690 ' ' <repeats 200 times>...
     This function removes the prefix (including the optional <b_N>,
     and expands the count, if any.
     NOTE: value might end with ... if overflow max repeats  *)
  let parse value =
    match String.index_opt value ' ' with
    | None -> None (* NOTE: this should really never happen *)
    | Some i -> (
        let value = Util.string_sub_to_end value (i + 1) in
        let value_opt =
          if String.length value > 0 && value.[0] = '<' then
            String.index_opt value ' '
            |> Option.map (fun i -> Util.string_sub_to_end value (i + 1))
          else Some value
        in
        match value_opt with
        | None -> None (* NOTE: this should really never happen *)
        | Some value -> parse_repeat value)
end

module Attribute = struct
  type t = {
    c_name : string;
    type_ : Variable_type.t;
    digits : int;
    scale : int;
    flags : Cob_flag.Set.t;
  }

  type type_arg = TypeInt of int | TypeStr of string

  let create c_name type_ digits scale int_flags =
    let type_ =
      match type_ with
      | TypeInt i -> Variable_type.of_int i
      | TypeStr s -> Variable_type.of_string s
    in
    let flags = Cob_flag.Set.of_int int_flags in
    { c_name; type_; digits; scale; flags }

  let has a flag = Cob_flag.Set.mem flag a.flags

  let get_details (a : t) size =
    let open Variable_type in
    let open Variable_detail in
    match a.type_ with
    | BOOLEAN ->
        ( BIT,
          [
            {
              type_ = "number";
              name = "digits";
              value = string_of_int a.digits;
            };
          ] )
    | NUMERIC_BINARY when has a IS_POINTER ->
        ( POINTER,
          [
            {
              type_ = "number";
              name = "digits";
              value = string_of_int a.digits;
            };
          ] )
    | NUMERIC_DISPLAY | NUMERIC_PACKED | NUMERIC_BINARY | NUMERIC_FLOAT
    | NUMERIC_DOUBLE | NUMERIC_EDITED ->
        ( a.type_,
          [
            {
              type_ = "boolean";
              name = "signed";
              value = string_of_bool (has a HAVE_SIGN);
            };
            {
              type_ = "number";
              name = "digits";
              value = string_of_int a.digits;
            };
            { type_ = "number"; name = "scale"; value = string_of_int a.scale };
          ] )
    | GROUP | ALNUM | ALPHANUMERIC_ALL | ALPHANUMERIC | NATIONAL ->
        ( a.type_,
          [ { type_ = "number"; name = "size"; value = string_of_int size } ] )
    | UNKNOWN | NUMERIC_L_DOUBLE | NUMERIC_FP_DEC64 | NUMERIC_FP_DEC128
    | NUMERIC_FP_BIN32 | NUMERIC_FP_BIN64 | NUMERIC_FP_BIN128 | NUMERIC_COMP5
    | ALPHANUMERIC_EDITED | NATIONAL_EDITED | INTEGER | BIT | POINTER ->
        (a.type_, [])

  let format a value field_size =
    if value = "" then None
    else
      match a.type_ with
      | NUMERIC_DISPLAY ->
          Some (Numeric_value_parser.format value field_size a.scale a.flags)
      | GROUP | NUMERIC_EDITED | ALPHANUMERIC | ALPHANUMERIC_EDITED | NATIONAL
      | NATIONAL_EDITED ->
          Some (Alphanumeric_value_parser.format value field_size)
      | UNKNOWN | BOOLEAN | NUMERIC_BINARY | NUMERIC_COMP5 | NUMERIC_PACKED
      | NUMERIC_FLOAT | NUMERIC_DOUBLE | NUMERIC_L_DOUBLE | NUMERIC_FP_DEC64
      | NUMERIC_FP_DEC128 | NUMERIC_FP_BIN32 | NUMERIC_FP_BIN64
      | NUMERIC_FP_BIN128 | ALNUM | ALPHANUMERIC_ALL | INTEGER | BIT | POINTER
        ->
          (* FIXME: use Logs. *)
          (* Log.error ["Unsupported type for format: "; String.escaped value]; *)
          None

  (* When value is obtained from a field (either using f_N.data
     or cob_get_field_str(f_N), it is prefixed by 0x... ; otherwise
     if it is raw storage (b_N), it has no prefix. It may also be
     suffixed by a repeat count, and also by "...".
     This function allows to remove the prefix when present,
     expand the repeat count, and remove the final "..." *)
  let parse_common value =
    begin if value = "" then None
      else if String.starts_with ~prefix:"0x" value then
        Cobol_field_data_parser.parse value
      else Cobol_field_data_parser.parse_repeat value
    end
    |> Option.map (fun value ->
        if String.ends_with ~suffix:"..." value then
          String.sub value 0 (String.length value - 3)
        else value)

  (* Only called by Debugger_variable.set_value, which is called when
     processing stack variables, or when updating variable description
     (in this case, only when cob_get_field_str is missing) *)
  let parse a value field_size =
    Option.bind (parse_common value) (fun value ->
        match a.type_ with
        | NUMERIC_DISPLAY ->
            Some (Numeric_value_parser.parse value field_size a.scale a.flags)
        | NUMERIC_EDITED | ALNUM | ALPHANUMERIC | ALPHANUMERIC_ALL
        | ALPHANUMERIC_EDITED | NATIONAL | NATIONAL_EDITED ->
            Some (Alphanumeric_value_parser.parse value field_size)
        | INTEGER | GROUP -> Some value
        | UNKNOWN | BOOLEAN | NUMERIC_BINARY | NUMERIC_COMP5 | NUMERIC_PACKED
        | NUMERIC_FLOAT | NUMERIC_DOUBLE | NUMERIC_L_DOUBLE | NUMERIC_FP_DEC64
        | NUMERIC_FP_DEC128 | NUMERIC_FP_BIN32 | NUMERIC_FP_BIN64
        | NUMERIC_FP_BIN128 | BIT | POINTER ->
            (* FIXME: use logs *)
            (* Log.emit ["Unsupported type for parse: "; String.escaped value]; *)
            None)

  let re_leading_zeroes = Str.regexp {|^[-+]?0*|}

  let remove_leading_zeroes value =
    if
      String.length value <= 0
      || String.starts_with ~prefix:"0x" value
      || String.starts_with ~prefix:"\"" value
    then value
    else if Util.matches re_leading_zeroes value then
      let sign = if String.starts_with ~prefix:"-" value then "-" else "" in
      let fixed_val = Str.replace_first re_leading_zeroes "" value in
      if
        String.length fixed_val <= 0 || String.starts_with ~prefix:"." fixed_val
      then sign ^ "0" ^ fixed_val
      else sign ^ fixed_val
    else value

  (* Only called by Debugger_variable.set_value_preformatted, which is called when
     updating variable description when cob_get_field_str is present *)
  let parse_preformatted a value =
    Option.bind (parse_common value) (fun value ->
        match a.type_ with
        | BOOLEAN | NUMERIC_DISPLAY | NUMERIC_BINARY | NUMERIC_COMP5
        | NUMERIC_PACKED | NUMERIC_FLOAT | NUMERIC_DOUBLE | NUMERIC_L_DOUBLE
        | NUMERIC_FP_DEC64 | NUMERIC_FP_DEC128 | NUMERIC_FP_BIN32
        | NUMERIC_FP_BIN64 | NUMERIC_FP_BIN128 ->
            Some (remove_leading_zeroes (Util.string_sub value 1 1))
        | UNKNOWN | GROUP | NUMERIC_EDITED | ALNUM | ALPHANUMERIC
        | ALPHANUMERIC_ALL | ALPHANUMERIC_EDITED | NATIONAL | NATIONAL_EDITED
        | INTEGER | BIT | POINTER ->
            Some value)
end

module Debugger_variable = struct
  type t = {
    cob_name : string;
    c_name : string;
    fun_name : string; (* actually namespace : <global> or function name *)
    root_c_file : string;
    is_field : bool;
    attribute : Attribute.t;
    size : int;
    mutable value : string;
    mutable parent : t option;
    mutable children : t Str_map.t;
    displayable_type : string;
    details : Variable_detail.t list;
  }

  let create cob_name c_name fun_name root_c_file is_field attribute size =
    let type_, details = Attribute.get_details attribute size in
    {
      cob_name;
      c_name;
      fun_name;
      root_c_file;
      is_field;
      attribute;
      size;
      value = "unset";
      parent = None;
      children = Str_map.empty;
      displayable_type = Variable_type.to_string type_;
      details;
    }

  let add_child dv child =
    assert (child.parent = None);
    child.parent <- Some dv;
    dv.children <- Str_map.add child.cob_name child dv.children

  let has_children dv = Str_map.cardinal dv.children > 0

  (* Update the variable's value.
     Called mainly on raw storage (locals/stack), and also
     on fields when cob_get_field_str is absent.
     Called by Mi2.get_local_storage_variables and Mi2.eval_variable. *)
  let set_value dv value =
    dv.value <-
      Option.value ~default:"null" (Attribute.parse dv.attribute value dv.size)

  (* Update the variable's value, assuming preformatted input.
     Called on fields processed with cob_get_field_str, when present.
     Called by Mi2.eval_variable. *)
  let set_value_preformatted dv value =
    dv.value <-
      Option.value ~default:"null"
        (Attribute.parse_preformatted dv.attribute value)

  (* Format a value so that it can be stored.
     Used for raw storage (b_N), and also on fields
     when cob_put_field_str is absent (f_N.data).
     Called by Mi2.set_debugger_variable. *)
  let format_value dv value =
    Option.value ~default:"" (Attribute.format dv.attribute value dv.size)
end

module Thread = struct
  type t = { id : int; target_id : int; name : string option }
end

module Stack = struct
  type t = {
    level : int;
    function_ : string;
    file : string;
    line : int;
    line_contents : string;
  }
end

module Localized_symbol = struct
  type t = { symbol : Symbol.t; filename : string }

  let of_file_symbols (file_symbols : File_symbols.t) =
    List.map
      (fun symbol -> { symbol; filename = file_symbols.fullname (* filename *) })
      file_symbols.symbols
end
