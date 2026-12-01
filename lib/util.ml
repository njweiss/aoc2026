let read_file path = In_channel.with_open_text path In_channel.input_all
let read_lines path = In_channel.with_open_text path In_channel.input_lines

module Freq (Ord : Map.OrderedType) = struct
  module M = Map.Make (Ord)

  let of_list xs =
    List.fold_left
      (fun acc x ->
        M.update x (function None -> Some 1 | Some c -> Some (c + 1)) acc)
      M.empty xs
end

module IntFreq = Freq (Int)
module StringFreq = Freq (String)
module CharFreq = Freq (Char)
