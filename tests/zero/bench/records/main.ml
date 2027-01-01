type particle = { x : float; y : float; vx : float; vy : float }

let () =
  let particles =
    Array.init 100000 (fun i -> { x = float i; y = 0.0; vx = float (i mod 7); vy = 1.0 })
  in
  for _ = 1 to 100 do
    for i = 0 to Array.length particles - 1 do
      let p = particles.(i) in
      particles.(i) <- { p with x = p.x +. p.vx *. 0.5; y = p.y +. p.vy *. 0.5; vy = p.vy -. 0.25 }
    done
  done;
  let total = Array.fold_left (fun a p -> a +. p.x +. p.y) 0.0 particles in
  Printf.printf "%d\n" (truncate total)
