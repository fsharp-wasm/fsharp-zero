// an array of small records, each replaced every step: what a value layout would keep flat
module Bench

type Particle =
    { X: float
      Y: float
      VX: float
      VY: float }

[<EntryPoint>]
let main _ =
    let particles =
        Array.init 100000 (fun i -> { X = float i; Y = 0.0; VX = float (i % 7); VY = 1.0 })

    for _ in 1 .. 100 do
        for i in 0 .. particles.Length - 1 do
            let p = particles[i]

            particles[i] <-
                { p with
                    X = p.X + p.VX * 0.5
                    Y = p.Y + p.VY * 0.5
                    VY = p.VY - 0.25 }

    let mutable total = 0.0

    for p in particles do
        total <- total + p.X + p.Y

    System.Console.WriteLine(string (int64 total))
    0
