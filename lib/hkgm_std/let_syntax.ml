open Base

module Or_error = struct
  let ( let* ) x f = Or_error.bind ~f x
  let ( let+ ) x f = Or_error.map ~f x
end

module Option = struct
  let ( let* ) x f = Option.bind ~f x
  let ( let+ ) x f = Option.map ~f x
end
