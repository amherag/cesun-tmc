(ns cesun-tmc.core
  (:gen-class)
  (:require
   [clojure-csv.core :as csv]
   [clatrix.core :as cl]))

(def *debug? true)
(defmacro dbg[x] `(let [x# ~x] (if *debug? (println '~x "=" x#)) x#))

;; f(x)

(defn y=x [x]
  x)

(defn y=logx [x]
  (Math/log x))

(defn y=x3+5 [x]
  (+ (Math/pow x 3) 5))

(defn y=x2-2 [x]
  (- (Math/pow x 2) 2))

(defn y=x+3 [x]
  (+ x 3))

(defn y=sinx [x]
  (Math/sin x))

(defn y=sin5x [x]
  (Math/sin (* 5 x)))

(defn y=|x+3||x-1|2 [x]
  (* (+ x 3)
     (Math/pow (- x 1) 2)))

;; methods

(defn rtbis [fun x1 x2 eps iter]
  (loop [a x1
         b x2
         i (dec iter)]
    (let [ares (Math/abs (fun a))
          bres (Math/abs (fun b))]
      ;; debugueando
      (if (< ares bres)
        (dbg ares)
        (dbg bres))
      ;; debugueando
      (if (or (< ares eps)
              (< bres eps)
              (neg? i))
        (if (< ares bres)
          (float a)
          (float b))
        (if (< ares bres)
          (recur a
                 (/ (+ a b) 2)
                 (dec i))
          (recur (/ (+ a b) 2)
                 b
                 (dec i))))
      )))

(defn rtsec [fun x1 x2 eps iter]
  (loop [xi-1 x1
         xi x2
         i (dec iter)]
    ;; debugueando
    (if (< (Math/abs (fun xi-1))
           (Math/abs (fun xi)))
      (dbg (Math/abs (fun xi-1)))
      (dbg (Math/abs (fun xi))))
    ;; debugueando
    (let [xi+1 (- xi (/ (* (fun xi) (- xi xi-1))
                        (- (fun xi) (fun xi-1))))]
      (if (or (< (Math/abs (fun xi)) eps)
              (neg? i))
        xi+1
        (recur xi
               xi+1
               (dec i))))))

(defn rtfp [fun x1 x2 eps iter]
  (loop [xi-1 x1
         xi x2
         i (dec iter)]
    (let [xi+1 (/ (- (* xi-1 (fun xi))
                     (* xi (fun xi-1)))
                  (- (fun xi)
                     (fun xi-1)))]
      (dbg (fun xi+1))
      (dbg xi-1)
      (dbg xi)
      (if (or (< (Math/abs (fun xi+1)) eps)
              (neg? i))
        xi+1
        (recur xi
               xi+1
               (dec i)
               )
        ))))

(defn rtridd [fun x1 x2 eps iter]
  (let [sign (fn [num]
               (cond (pos? num) 1
                     (neg? num) -1
                     true 0))]
    (loop [x1 x1
           x2 x2
           i (dec iter)]
      (let [x3 (/ (+ x1 x2) 2)
            x4 (+ x3 (* (- x3 x1)
                        (/ (* (sign (- (fun x1)
                                       (fun x2)))
                              (fun x3))
                           (Math/sqrt (- (Math/pow (fun x3) 2)
                                         (* (fun x1)
                                            (fun x2)))))))]
        (dbg (Math/abs (fun x4)))
        (if (or (< (Math/abs (fun x4)) eps)
                (neg? i))
          x4
          (recur x3
                 x4
                 (dec i)))))))

(defn rtdekker [fun x1 x2 eps iter]
  (loop [a x1
         b x2
         c x2
         fa (fun x1)
         fb (fun x2)
         fc (fun x2)
         i (dec iter)]
    (let [fa (fun a)
          fb (fun b)
          s (if (and (not= fa fc)
                     (not= fb fc))
              ;; interpolación cuadrática inversa
              (do
                (println :interpolacion)
                (+ (/ (* a fb fc)
                      (* (- fa fb)
                         (- fa fc)))
                   (/ (* b fa fc)
                      (* (- fb fa)
                         (- fb fc)))
                   (/ (* c fa fb)
                      (* (- fc fa)
                         (- fc fb)))))
              ;; secante
              (do
                (println :secante)
                (- b (/ (* fb (- b a))
                        (- fb fa)))))
          ;; aqui
          fs (fun s)
          ]
      
      ;; (dbg a)
      ;; (dbg b)
      ;; (dbg c)
      ;; (dbg fa)
      ;; (dbg fb)
      ;; (dbg fc)
      
      (dbg s)
      (let [not-lost? (< (* fa fs) 0)]
        (if (or (< (Math/abs (- b a)) eps)
                (< i 0))
          s
          (recur (if not-lost? a s)
                 (if not-lost? s b)
                 b
                 (if not-lost? fa fs)
                 (if not-lost? fs fb)
                 fb
                 (dec i)
                 ))))))

(rtdekker y=x3+5 -2 -1 1E-8 200)

(defn rtbrent [fun x1 x2 eps iter]
  (loop [a x1
         b x2
         c x2
         d x2
         fa (fun x1)
         fb (fun x2)
         fc (fun x2)
         flag true
         i (dec iter)]
    (let [fa (fun a)
          fb (fun b)
          s (if (and (not= fa fc)
                     (not= fb fc))
              ;; interpolación cuadrática inversa
              (do
                (println :interpolacion)
                (+ (/ (* a fb fc)
                      (* (- fa fb)
                         (- fa fc)))
                   (/ (* b fa fc)
                      (* (- fb fa)
                         (- fb fc)))
                   (/ (* c fa fb)
                      (* (- fc fa)
                         (- fc fb)))))
              ;; secante
              (do
                (println :secante)
                (- b (/ (* fb (- b a))
                        (- fb fa)))))
          ;; aqui
          slow? (or (> s b)
                    (< s (* 0.25 (+ (* 3 a) b)))
                    (and flag
                         (>= (Math/abs (- s b))
                             (* 0.5 (Math/abs (- b c)))))
                    (and flag
                         (< (Math/abs (- b c))
                            eps))
                    (and (not flag)
                         (< (Math/abs (- c d))
                            eps))
                    (and (not flag)
                         (>= (Math/abs (- c d))
                             (* 0.5 (Math/abs (- b c))))))
          s (if slow?
              ;; bisección
              (do
                (println :biseccion)
                (* 0.5 (+ a b)))
              s
              )
          fs (fun s)
          ]
      (dbg s)
      (let [not-lost? (< (* fa fs) 0)
            fa-lt-fb? (< (Math/abs fa)
                         (Math/abs fb))]
        (if (or (< (Math/abs (- b a)) eps)
                (< i 0))
          s
          (recur (if fa-lt-fb?
                   (if not-lost? s b)
                   (if not-lost? a s))
                 (if fa-lt-fb?
                   (if not-lost? a s)
                   (if not-lost? s b))
                 b
                 c
                 (if fa-lt-fb?
                   (if not-lost? fs fb)
                   (if not-lost? fa fs))
                 (if fa-lt-fb?
                   (if not-lost? fa fs)
                   (if not-lost? fs fb))
                 fb
                 (if slow? true false)
                 (dec i)
                 )
          )))))

(average [9
          9
          9.5])


(def subjects ["Bisección" "Falso-Positivo" "Secante" "Ridder"])
(def students ["Barba Quezada, Marcelino"
               "Hernandez Soria, Eric Daev"
               "Sanchez Bravo, Fernando"
               "Cardenas Flores, Carlos Esai"])

(defn examen-orden [students subjects]
  (dorun (map (fn [volatile fixed]
                (println (str (nth students fixed) " \t\t "
                              (nth subjects volatile))))
              (shuffle (range 0 (count students)))
              (range 0 (count students)))))

(examen-orden students subjects)

;; criterios a calificar:
;; imprimir el error en cada iteración (2 puntos)
;; el método debe estar encapsulado en su propia función/método (1 punto)
;; los errores deben coincidir con los míos (2 puntos)
;; el error debe tender a 0 (3 puntos)
;; el método debe detenerse ya sea después de llegar a cierto epsilon o después de N iteraciones (1 punto)
;; la función matemática a evaluar debe estar en su propia función/método (1 punto)



(rtdekker y=|x+3||x-1|2
          -4 1.25 1E-8 200)
(rtbrent y=|x+3||x-1|2
         -4 1.25 1E-8 200)

(rtdekker y=x2-2 5 6 1E-8 200)
(rtbrent y=x2-2 -2 -1 1E-8 200)

(rtbrent y=x3+5 -2 -1 1E-8 200)
(rtdekker y=x3+5 -2 -1 1E-8 200)

(rtdekker y=logx 0.1 2.5 1E-8 200)
(rtbrent y=logx 0.1 2.5 1E-8 200)

(rtfp y=x2-2 -1 2 1E-6 20)
(rtfp y=x3+5 -2 -1 1E-6 20)
(rtridd y=x2-2 -1 2 1E-6 20)
(rtridd y=logx 0.1 2.5 1E-60 200)

;; examen
(rtridd y=logx 0.1 2.5 1E-3 20)
;;
(rtsec y=logx 0.1 2.5 1E-3 20)
;; 
(rtbis y=x2-2 -2 -1 1E-10 200)
;; carlos
(rtfp y=x2-2 -2 -1 1E-10 200)

(rtsec y=x -20 -19 1E-3 20)
(rtsec y=x2-2 -5 10 1E-3 20)

(Math/sin 2.71)

(Math/sin (let [xi -0.03
                xi-1 0.2
                fn (fn [x]
                     (Math/sin (* x 5)))]
            (- xi (/ (* (dbg (fn xi)) (dbg (- xi xi-1)))
                     (- (fn xi)
                        (fn xi-1))))))

(Math/sin (* 5 -0.03))
(Math/sin (* 5 0.2))
(- 0.03 (/ (* -0.1494 -0.23)
   (- -0.1494 0.8414)))

(Math/sin 3.88)
(Math/sin 2)
(Math/sin 5)
(Math/sin 3.46)
;; 2da clase
;; a mano yo
(rtsec y=sinx 2 5 1E-3 20)
(rtsec y=sinx 2 5 1E-3 20)
;; a mano ellos
(rtsec y=sin5x 0.1 0.2 1E-3 10)
;; en su programa
(rtbis y=logx 0.1 2.5 1E-3 10)
;; ejercicio
(rtsec y=logx 0.1 2.5 1E-3 20)
;; 2da clase

(rtbis y=x -6 6 1E-3 10)

;;
(rtbis y=x3+5 -2 -1 1E-3 10)
(rtbis y=x2-2 6 -6 1E-3 10)
;;

(rtbis y=logx 0.1 2.5 1E-3 10)

(rtsec y=sin5x 0.1 0.2 1E-3 10)
(rtbis y=sin5x -20 20 1E-3 10)




(defn deaccent [str]
  "Remove accent from string"
  ;; http://www.matt-reid.co.uk/blog_post.php?id=69
  (let [normalized (java.text.Normalizer/normalize str java.text.Normalizer$Form/NFD)]
    (clojure.string/replace normalized #"\p{InCombiningDiacriticalMarks}+" "")))

(def tijuana (csv/parse-csv (slurp "/Users/Amherag/bric-k/find_brick/nacional.csv")))
(def tijuana (csv/parse-csv (slurp "/Users/Amherag/bric-k/find_brick/denue.csv")))

(defn get-names [db]
  (map first db))

(sort-by second > (frequencies
                   (map #(-> % deaccent clojure.string/lower-case)
                        (flatten
                         (map (fn [name]
                                (clojure.string/split name #"\s"))
                              (map (fn [name]
                                     (clojure.string/replace name #"[,.]" ""))
                                   (map second tijuana))
                              )))))

(dorun (map #(-> % first name println)
     (map vector
     (map (fn [name]
            (loop [cats categorias]
              (if (empty? cats)
                :otro
                (if (not (apply = (map (fn [cat]
                                         (re-find (re-pattern cat) name))
                                       (second (first cats)))))
                  (first (first cats))
                  (recur (rest cats))))
              )
            )
          (map #(-> % first deaccent clojure.string/lower-case) tijuana))
     (map #(-> % first deaccent clojure.string/lower-case) tijuana))))

(def categorias
  {:herreria ["herreria" "soldadura" "acero" "aceros" "metal" "herrero" "fierro" "hojalateria" "laminados" "metalicas"]
   :ferreteria ["ferreteria" "ferreterias" "tornillos" "femco"]
   :pinturas ["pinturas" "pintura" "sherwin" "williams" "comex" "paint"]
   :materiales-construccion ["materiales" "construccion" "arena" "grava" "pisos" "herramientas" "concreto" "concretos" "cemento" "cementos" "recubrimientos" "femco" "marmol" "abastecedora" "plasticos" "home" "depot"]
   :carpinteria ["carpinteria" "carpintero" "madereria" "maderas" "puertas" "madera" "femco" "madederia" "madererias" "triplay"]
   :plomeria ["plomeria" "femco"]
   :vidrieria ["vidrieria" "vidrios" "vidriera" "aluminios" "aluminio"]
   :electricidad ["electricidad" "electrica" "electricos" "femco"]})

(frequencies [1 1 2 2 2 3 3 3 3 3])

(get-names tijuana)

"vidriera" "vidriería" "vidrieria"
"ferretería" "ferreteria" "ferreterías"
"pintura" "pinturas"
"maderería" "madereria"
"carpintería" "carpinteria"
"cemento" "cementos" "concreto" "concretos"


(nth tijuana 0)
(nth tijuana 9)





;; interpolación
;; fórmula de Lagrange

(def points [[-3 9] [-2 4] [-1 1] [0 0] [1 1] [2 4] [3 9]])

(def points [[0 -3] [1 -2] [2 5] [3 24] [4 61]])

(defn lagrange [x points]
  (loop [index 0
         result 0]
    (if (= index (count points))
      result
      (recur (inc index)
             (+ result
                (let [yn (second (nth points index))]
                  (* (dbg yn) (/ (reduce * (map (fn [point i]
                                                  (let [xn (first point)]
                                                    (if (= index i)
                                                      1
                                                      (- x xn))))
                                                points
                                                (range (count points))))
                                 (reduce * (map (fn [point i]
                                                  (let [xn (first point)]
                                                    (if (= index i)
                                                      1
                                                      (- (first (nth points index)) xn))))
                                                points
                                                (range (count points))))))))))))

(defn ratint [x points]
  (let [closest (sort-by first (map (fn [point]
                                      [(Math/abs (- x (first point)))
                                       (second point)]) points))]
    (if (= (first (first closest)) 0)
      (second (first closest))))
  )

(defn ratint [x points]
  (let [xs (map first points)
        ys (map second points)]
    (loop [m])))

points
(ratint -3 points)



(defn linear-regression [x Y a i]
  (let [m (first (cl/size Y)) ;; cuántos datos tenemos
        X (add-ones x)] ;; se añade una columna de 1 a las x
    (loop [Gamma (cl/zeros 1 2) ;; buscamos 2 coeficientes
           i i]
      (if (zero? i)
        Gamma
        (let [ans (cl/* X (cl/t Gamma))
              diffs (cl/- ans Y)
              dx (cl/* (cl/t diffs) X)
              adjust-x (cl/* dx (/ a m))]
          (recur (cl/- Gamma adjust-x)
                 (dec i)))))))

;;(lagrange 5 points)







(defn add-ones
  [x]
  (let [width (first (cl/size x))
        new-row (vec (repeat width 1))
        new-mat (cl/matrix new-row)]
    (cl/hstack new-mat x)))

(defn linear-regression [x Y a i]
  (let [m (first (cl/size Y)) ;; cuántos datos tenemos
        X (add-ones x)] ;; se añade una columna de 1 a las x
    (loop [Gamma (cl/zeros 1 (second (cl/size X))) ;; buscamos 2 coeficientes
           i i]
      (if (zero? i)
        Gamma

        
        (let [ans (cl/* X (cl/t Gamma))
              diffs (cl/- ans Y)
              dx (cl/* (cl/t diffs) X)
              adjust (cl/* dx (/ a m))] ;; esa división es una división normal
          (recur (cl/- Gamma adjust)
                 (dec i)))))))






(def x (cl/matrix [0 1 2 3 4]))
(def x (cl/matrix [[0 0] [1 1] [2 2] [3 3] [4 4]]))

(linear-regression x
                   Y
                   0.01 10000) ;; el segundo número en el resultado es la pendiente

(def Y (cl/matrix [0 10 20 30 40]))
(def Y (cl/matrix [2 3 4 5 6]))
(def X (add-ones x))



(def Gamma (cl/zeros 1 2))

;; ejemplo de una multiplicación de matrices
(cl/* (cl/matrix [[10 11 12]
                  [13 14 15]])
      (cl/matrix [[1 2]
                  [3 4]
                  [5 6]]))

;; ejemplo de una resta de matrices
(cl/- (cl/matrix [[10 10]
                  [10 10]])
      (cl/matrix [[1 2]
                  [3 4]]))

(cl/* X (cl/t Gamma))

(cl/t (cl/matrix [[0 1 2 3]
                  [0 10 20 30]]))

(linear-regression x
                   Y
                   0.0003 100)
