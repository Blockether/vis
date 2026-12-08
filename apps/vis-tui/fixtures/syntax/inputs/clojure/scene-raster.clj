
                    vx
                    (- (aget c 0) (aget a 0))

                    vy
                    (- (aget c 1) (aget a 1))

                    vz
                    (- (aget c 2) (aget a 2))

                    nx
                    (- (* uy vz) (* uz vy))

                    ny
                    (- (* uz vx) (* ux vz))

                    nz
                    (- (* ux vy) (* uy vx))

                    len
                    (Math/sqrt (+ (* nx nx) (* ny ny) (* nz nz)))

                    lit
                    (if (pos? len) (max 0.0 (/ (+ (* nx lx) (* ny ly) (* nz lz)) len)) 0.0)

                    ink
                    (if emissive? base (shade base (+ ambient (* diffuse lit))))]

                (when (SceneRaster/fillTriangle pixels
                                                zbuf
                                                (int pw)
                                                (int ph)
                                                pa
                                                pb
                                                pc
                                                area
                                                (unchecked-int ink))
                  (vreset! drawn true))))))
        (when (and @facing (not @drawn) (project ox oy oz pa))
          (let [px
                (long (Math/floor (aget pa 0)))

                py
                (long (Math/floor (aget pa 1)))]

            (when (and (< -1 px pw) (< -1 py ph))
              (plot! (+ px (* py pw))
                     (aget pa 2)
