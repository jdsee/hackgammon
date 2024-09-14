open Base

let concat_string_blocks blocks =
  List.reduce_exn blocks ~f:(List.map2_exn ~f:( ^ ))
;;

