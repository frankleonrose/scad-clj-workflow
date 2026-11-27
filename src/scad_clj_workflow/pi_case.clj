(ns scad-clj-workflow.pi-case
  (:require
   [scad-clj-workflow.extra.clip :refer [clip largest-dimension]]
   [scad-clj.model :as m]
   [scad-clj-workflow.helpers :refer [render]]))

;; 85 mm × 56 mm × 17 mm
;; 58 mm × 49 mm
(m/fn! 40)
(def num-sides 40)

(def credits "Shed PI - Frank Leon Rose - 2026-11-16")

(def m2-tap-hole-radius 0.8)
(def m2-self-tap-start-radius 1.32)

(def pi-through-hole-radius (/ 2.7 2.0))

(def wall-thickness 1.5)
(def box-margin 3) ;; audio jack hangs off 0.11" (2.79mm)

(def board {:x 85
            :y 56
            :z 1.65})
(def board-color [0.5 0 0 0.5])
(def pi-height 28.956) ;; 1.14"
(def pi-x (+ wall-thickness box-margin))
(def pi-y (+ wall-thickness box-margin))
(def pi-board-thickness (:z board))
(def pi-mount-height 3)
(def poe-board-height 18)
(def fan-x 19.939) ;; 0.785"
(def fan-y 29.464) ;; 1.16"

(def box-length (+ (:x board) (* 2 wall-thickness) (* 2 box-margin)))
(def box-width (+ (:y board) (* 2 wall-thickness) (* 2 box-margin)))
(def box-height (+ pi-height (* 2 wall-thickness) (* 2 box-margin)))
(def vent-margin 3)
(def vent-radius 1.2)

(defn cube [{:keys [x y z]}]
  (m/cube x y z :center false))

(defn teardrop [radius angle height]
  (let [half-pi (/ Math/PI 2)
        max-angle (- half-pi 0.01)
        min-angle 0 ;; (/ Math/PI 12)
        angle (cond
                (< angle min-angle) min-angle
                (< max-angle angle) max-angle
                :else angle)
        x (* radius (Math/sin angle))
        y (* radius (Math/cos angle))
        cos-a (Math/cos angle)
        sin-a (Math/sin angle)
        y-top (* radius (+ cos-a (* sin-a sin-a (/ cos-a))))]
    (->> (m/union
          (m/cylinder radius height)
          (->> (m/polygon [[0 y-top] [x y] [(- x) y]])
               (m/extrude-linear {:height height}))))))

(defn wall [length height margin hole-radius]
  (m/with-fn num-sides
    (let [hole-length (- length (* 2 margin))
          hole-height (- height (* 2 margin))
          hole-unit (* 4 hole-radius)
          rows (quot hole-height hole-unit)
          row-excess (mod hole-height hole-unit)
          row-step (+ hole-unit (/ row-excess rows))
          cols (quot hole-length hole-unit)
          col-excess (mod hole-length hole-unit)
          col-step (+ hole-unit (/ col-excess cols))]
      (m/difference
       (cube {:x length :y wall-thickness :z height})
       (->> (for [r (range -1 (inc rows))
                  c (range -1 (inc cols))
                  :let [c (+ c 0.5 (* 0.5 (mod r 2))) ;; Offset 0.5 every row
                        r (+ r 0.5)]]
              [(+ (* c col-step) margin)
               (+ (* r row-step) margin)])
            (filter (fn [[x y]]
                      (and (< margin x hole-length)
                           (< margin y hole-height))))
            (map (fn [[x y]]
                   (->> (teardrop hole-radius (/ Math/PI 3) 10)
                        (m/translate [x y 0]))))
            (apply m/union)
            (m/rotate [(/ Math/PI 2) 0 0]))))))

(def pi-hole-centers
  (for [x (range 2)
        y (range 2)]
    [(+ 3.5 (* 58 x))
     (+ 3.5 (* 49 y))]))

(def pi-ports
  (let [overhang 2.5
        left (- overhang)
        right (+ overhang (:x board))
        port-cube (fn [length width height center]
                    (->> (cube {:x length :y width :z height})
                         (m/translate [(- right length) (- center (/ width 2)) pi-board-thickness])))
        port-cube-bottom-left (fn [length width height center]
                                (->> (cube {:x length :y width :z height})
                                     (m/translate [left (- center (/ width 2)) (- height)])))]
    (m/union
     (port-cube ;; Ethernet port 45.75mm center from side, 0.63" wide
      22 16 13.5 45.75)
     (port-cube ;; USB Ports 27mm center from side, 0.585" (14.859mm) wide
      16 14.859 16.0 27)
     (port-cube ;; USB Ports 9mm center from side
      16 14.859 16.0 9)
     (port-cube-bottom-left ;; SD Card Ports 28mm center from side, 0.435" (11.049mm) wide
      15.75 11.049 1.5 28))))

(def pi-mounting-holes
  (->> pi-hole-centers
       (map (fn [[x y]]
              (->> (m/cylinder pi-through-hole-radius 20)
                   (m/translate [x y 0]))))
       (apply m/union)))

(def poe-board
  (->> (m/difference
        (->> (cube {:x (+ (* 2 3.5) 58) :y (+ (* 2 3.5) 49) :z pi-board-thickness})
             (m/intersection
              (->> ;; Rounded corners
               pi-hole-centers
               (map (fn [[x y]]
                      (->> (m/cylinder 3.5 20)
                           (m/translate [x y 0]))))
               (apply m/union)
               (m/hull))))
        pi-mounting-holes)
       (m/translate [0 0 poe-board-height])))

(def pi
  (m/with-fn num-sides
    (->> (m/union
          (m/difference
           (cube board)
           pi-mounting-holes)
          pi-ports
          poe-board)
         (m/color board-color)
         (m/translate [pi-x pi-y (+ wall-thickness pi-mount-height)]))))

(def corner-xyr (for [x (range 2)
                      y (range 2)]
                  [(* x box-length) (* y box-width)
                   (condp = [x y]
                     [1 1] Math/PI
                     [0 0] 0
                     [1 0] (/ Math/PI 2)
                     [0 1] (* 3 (/ Math/PI 2)))]))

(def badge
  "Text stamp using difference to get fine lines."
  (->> (m/difference
        (->> (m/square 80 6) ;; Tapered cube
             (m/extrude-linear {:height 5 :scale 0.25})
             (m/minkowski (m/sphere 1)) ;; Rounded
             (clip [0 0 0] [0 0 -1]) ;; Clipped to 0.5 high wafers
             (clip [0 0 0.5])
             (m/translate [31 4 0]))
        (->> (m/text credits :size 2.1)
             (m/extrude-linear {:height 4})
             (m/translate [5 3 0])))))

(def box-bottom
  (m/with-fn num-sides
    (let [port-holes (->> pi-ports
                          (m/translate [pi-x pi-y (+ wall-thickness pi-mount-height)])
                          (m/minkowski (->> (m/sphere 0.5)
                                            (m/scale [50 1 1])) #_(m/cube 10 2 2)))]
      (m/union
       (cube {:x box-length :y box-width :z wall-thickness})
       (->> badge
            (m/translate [10 20 wall-thickness]))
       (wall box-length box-height vent-margin vent-radius)
       (->> (wall box-length box-height vent-margin vent-radius)
            (m/translate [0 (- box-width wall-thickness) 0]))
       (->> (wall box-width box-height vent-margin vent-radius)
            (m/rotate [0 0 (/ Math/PI 2)])
            (m/translate [wall-thickness 0 0]))
       (->> (m/difference
             (->> (cube {:x wall-thickness :y box-width :z box-height})
                  (m/translate [(- box-length wall-thickness) 0 0]))
             port-holes))

       (->> ;; Mounting posts
        pi-hole-centers
        (map (fn [[x y]]
               (->> (m/difference
                     (m/cylinder (/ 6 2.0) pi-mount-height)
                     ;; Screw hole - conical
                     (m/cylinder [(* m2-self-tap-start-radius 0.8) m2-self-tap-start-radius]
                                 pi-mount-height))
                    (m/translate [x y (/ pi-mount-height 2)]))))
        (apply m/union)
        (m/translate [pi-x pi-y wall-thickness]))

       ;; Corner angled pillars
       (m/difference
        (->> corner-xyr
             (map (fn [[x y rot]]
                    (->> (m/cylinder 4 (* 2 box-height) :center false)
                         (m/translate [0 0 (- box-height)])
                         (m/rotate [-0.12 -0.12 0])
                         (m/rotate [0 0 (- rot (/ Math/PI 2))])
                         (m/translate [x y 0]))))
             (apply m/union)
             (clip [0 0 0] [0 0 -1])
             (clip [0 0 (- box-height wall-thickness)]))

        ;; Screw holes
        (->> corner-xyr
             (map (fn [[x y rot]]
                    (let [screw-hole-depth 4]
                      (->> (m/cylinder [(* m2-self-tap-start-radius 0.8) m2-self-tap-start-radius] screw-hole-depth :center true)
                           (m/translate [5 0 (- (/ screw-hole-depth 2))])
                           (m/rotate [0 0 (+ rot (/ Math/PI 4))])
                           (m/translate [x y 0])))))
             (apply m/union)
             (m/translate [0 0 (- box-height wall-thickness)]))
        port-holes
        (->> poe-board
             (m/translate [pi-x pi-y (+ wall-thickness pi-mount-height)])
             (m/minkowski (m/sphere 0.25))
             (m/projection false)
             (m/extrude-linear {:height 100})))))))

(def box-top
  (m/with-fn num-sides
    (m/difference
     (m/union
      (->> (cube {:x (- box-length (* 2 wall-thickness))
                  :y (- box-width (* 2 wall-thickness))
                  :z wall-thickness})
           (m/translate [wall-thickness wall-thickness (- box-height wall-thickness)]))
      (->> badge
           (m/rotate [Math/PI 0 (/ Math/PI 4)])
           (m/translate [30 15 (- box-height wall-thickness)])))

     ;; Vent holes
     (->> (for [i (range 60)
                :let [r (+ 5 (* 1.9 (/ (Math/pow i 1.01) 10)))
                      a (* 2 Math/PI (/ (Math/pow i 1.065) 10))
                      x (* r (Math/cos a))
                      y (* r (Math/sin a))]]
            (->> (m/cylinder 1.1 10)
                 (m/translate [x y box-height])))
          (apply m/union)
          (m/translate [fan-x fan-y 0]))

     ;; Screw holes
     (->> corner-xyr
          (map (fn [[x y rot]]
                 (->> (m/cylinder 1.3 (* 2 box-height) :center true)
                      (m/translate [5 0 0])
                      (m/rotate [0 0 (+ rot (/ Math/PI 4))])
                      (m/translate [x y 0]))))
          (apply m/union)))))

(def test-mounts
  (m/with-fn 40
    (m/union
     (->> (cube {:x 110 :y 20 :z wall-thickness})
          (m/translate [-60 -10 0]))

     (->> ;; Mounting posts
      (for [i (range -5 5)]
        [(* m2-tap-hole-radius (+ 1 (* (+ i 11) 0.05))) (* i 10) 0])
      (map (fn [[radius x y]]
             (->> (m/union
                   (m/difference
                    (m/cylinder (/ 6 2.0) pi-mount-height)
                    ;; Screw hole
                    (m/cylinder [(* radius 0.8) radius] pi-mount-height))
                   (->> (m/text (str (format "%.3f" radius)) :size 2)
                        (m/extrude-linear {:height 0.75})
                        (m/translate [-2 4 -1.5])))
                  (m/translate [x y wall-thickness]))))
      (apply m/union)

      (m/translate [0 0 wall-thickness])))))

(-> (m/union
     box-bottom
     #_box-top
     (->> box-top
          ;; Flipped
          (m/translate [0 10 (- box-height)])
          (m/rotate [Math/PI 0 0]))
     #_pi
     #_test-mounts)
    (render))