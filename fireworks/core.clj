(ns fireworks.core)

(def colors [[196 197 198] [208 209 210] [226 227 228] [46 47 48] [51 87 123] [21 27 33] [93 99 135] [201 207 213]])
(def chars ["✦" "★" "*" "+" "·" "○" "▪" "■"])

(defn particle [x y vx vy color life]
  {:x x :y y :vx vx :vy vy :color color :life life :max life :trail []})

(defn update-p [p]
  (let [{:keys [x y vx vy life trail]} p
        nx (+ x vx) ny (+ y vy)]
    (assoc p :x nx :y ny :vx (* vx 0.96) :vy (+ vy 0.08)
           :life (dec life) :trail (take 8 (cons [x y] trail)))))

(defn draw-p [p]
  (let [{:keys [x y color life max trail]} p
        fade (/ life max) color-i (min 7 (int (* (- 1 fade) 8)))
        c (nth colors color-i) ch (nth chars (min 7 (int (* fade 8))))
        sx (int (+ x 60)) sy (int (+ y 15))]
    (when (and (> sx 0) (< sx 120) (> sy 0) (< sy 30))
      (print (str "\033[" sy ";" sx "H\033[38;5;" (nth c (min 2 (int (* fade 3)))) "m" ch "\033[0m")))
    (doseq [[i [tx ty]] (map-indexed vector trail)
            :let [tf (- 1 (/ i 8)) tc (nth c (min 2 (int (* 3 tf))))
                  tch (nth chars (min 7 (+ 5 (int (* tf 3)))))
                  tsx (int (+ tx 60)) tsy (int (+ ty 15))]]
      (when (and (> tsx 0) (< tsx 120) (> tsy 0) (< tsy 30) (> tf 0.2))
        (print (str "\033[" tsy ";" tsx "H\033[38;5;" tc "m" tch "\033[0m"))))))

(defn burst [x y color size speed]
  (for [i (range size)
        :let [a (+ (* i (/ 6.28 size)) (rand 0.4))
              s (+ speed (rand speed))
              vx (* s (Math/cos a)) vy (* s (Math/sin a))]]
    (particle x y vx vy color (+ 25 (rand-int 30)))))

(defn willow [x y color]
  (for [a (range 0 6.28 0.2) d (range 2)
        :let [s (+ 1.5 (rand 2)) vx (* s (Math/cos a)) vy (* s (Math/sin a) 0.6)]]
    (particle x y vx vy color (+ 35 (rand-int 20)))))

(defn launch []
  (let [x (- (rand 40) 20) y (- (rand 10) 5) c (rand-int 8)]
    (if (< (rand) 0.6)
      (burst x y c 28 3.5)
      (willow x y c))))

(defn run []
  (loop [ps [] f 0]
    (print "\033[2J\033[H")
    (let [ups (->> ps (map update-p) (filter #(> (:life %) 0)))
          nps (if (and (zero? (mod f 18)) (< (rand) 0.8))
                (concat ups (launch)) ups)]
      (doseq [p nps] (draw-p p))
      (flush) (Thread/sleep 45)
      (when (< f 2500) (recur nps (inc f))))))

(defn -main []
  (println "🎆 ASCII FEUERWERK 🎆") (Thread/sleep 1500) (run)
  (print "\033[2J\033[H") (println "🎆 Ende! 🎆"))

(-main)