let bold fmt = Spices.(bold true default |> build) fmt
let grey fmt = Spices.(fg (Spices.color "#606060") default |> build) fmt

let orange_fg fmt =
  let orange = Spices.color "#FF8800" in
  Spices.(fg orange default |> build) fmt
;;

let orange_bg fmt =
  let orange = Spices.color "#FF8800" in
  Spices.(bg orange default |> build) fmt
;;
