(def ^:private degrees->radians (/ Math/PI 180.0))

(def colors
  {:black "черный"
   :red   "красный"
   :green "зелёный"})

(defn draw-line [printer from to color]
  (printer (format "...Чертим линию из (%s, %s) в (%s, %s) используя %s цвет."
                   (:x from) (:y from)
                   (:x to) (:y to)
                   (colors color))))

(defn calc-new-position [distance angle {:keys [x y]}]
  (let [angle-rad (* angle degrees->radians)
        new-x (+ x (* distance (Math/cos angle-rad)))
        new-y (+ y (* distance (Math/sin angle-rad)))]
    {:x (Math/round (float new-x))
     :y (Math/round (float new-y))}))

(defn move [state printer distance]
  (let [{:keys [position angle carriage-state color]} state
        new-pos (calc-new-position distance angle position)]
    (if (= carriage-state :down)
      (draw-line printer position new-pos color)
      (printer (format "Передвигаем на %s от точки (%s, %s)"
                       distance (:x position) (:y position))))
    (assoc state :position new-pos)))

(defn turn [state printer angle]
  (printer (format "Поворачиваем на %s градусов" angle))
  (update state :angle #(mod (+ % angle) 360.0)))

(defn carriage-up [state printer]
  (printer "Поднимаем каретку")
  (assoc state :carriage-state :up))

(defn carriage-down [state printer]
  (printer "Опускаем каретку")
  (assoc state :carriage-state :down))

(defn set-color [state printer color]
  (printer (format "Устанавливаем %s цвет линии." (colors color)))
  (assoc state :color color))

(defn set-position [state printer position]
  (printer (format "Устанавливаем позицию каретки в (%s, %s)."
                   (:x position) (:y position)))
  (assoc state :position position))

(defn initial-state []
  {:position {:x 0 :y 0}
   :angle 0.0
   :color :black
   :carriage-state :up})

(defn draw-triangle [printer size state]
  (letfn [(draw-side [s]
            (-> s
                (#(move % printer size))
                (#(turn % printer 120.0))))]
    (-> state
        (#(carriage-down % printer))
        (draw-side)
        (draw-side)
        (draw-side)
        (#(carriage-up % printer)))))

(defn draw-square [printer size state]
  (letfn [(draw-side [s]
            (-> s
                (#(move % printer size))
                (#(turn % printer 90.0))))]
    (-> state
        (#(carriage-down % printer))
        (draw-side)
        (draw-side)
        (draw-side)
        (draw-side)
        (#(carriage-up % printer)))))

(defn -main []
  (let [printer println
        state0 (initial-state)
        state1 (draw-triangle printer 100.0 state0)
        state2 (-> state1
                   (#(set-position % printer {:x 10 :y 10}))
                   (#(set-color % printer :red)))
        _ (draw-square printer 80.0 state2)]
    (printer "Черчение завершено")))

(-main)