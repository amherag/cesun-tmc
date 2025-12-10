(ns cljos.core)
;;-----The 'class' data structre-------------------

(defn check-if-abstract
  "Checks if the given method doesn't have an implementation."
  [fun]
  (if (empty? (rest (rest (second fun))))
    true
    (throw (Exception. (str "Method `" (name (first fun)) "` is not abstract.")))))

(defmacro afn
  "Similar to clojure.core/defn, but saves the function's definition in the var's
   :source meta-data."
  {:arglists (:arglists (meta (var defn)))}
  [fn-name & defn-stuff]
  `(do (defn ~fn-name ~@defn-stuff)
       (alter-meta! (var ~fn-name) assoc :source (quote ~&form))
       (var ~fn-name)))

;; Interface
;;; todos sus métodos no tengan implementación           XXXXXXX
;;; no se pueden hacer instancias de las interfaces      XXXXXXX
;;; las sub-clases deben implementar todos los métodos   XXXXXXX

;; Abstracta
;;; no se pueden hacer instancias de las abstractas      XXXXXXX
;;; los métodos abstractos deben implementarse en las sub-clases

(defn make-class
  [type extends vars methods]
  (if (re-seq #":Interface" (name type))
    ;; Interfaces
    (do
      (println "Interface.")
      {:fns   (or (into (extends :fns ) methods) {})
       :type  type}
      )
    (if (re-seq #":Abstract" (name type))
      ;; Abstract To Do
      (do
        (println "Abstract.")
        (if (re-seq #":Interface" (name (extends :type)))
          #dbg
          (if (clojure.set/subset?
               (clojure.set/difference (set (keys methods)) #{:init})
               (clojure.set/difference (set (keys (extends :fns))) #{:init}))
            (throw (Exception. (str "The following abstract methods were not implemented by class `" (name type) "`: "
                                    (clojure.string/join ", "
                                     (map name
                                         (clojure.set/difference
                                          (clojure.set/difference (set (keys (extends :fns))) #{:init})
                                          (clojure.set/difference (set (keys methods)) #{:init})))))))
            )
          )        
        {:vars  (or (into (extends :vars) vars)    {})
         :fns   (or (into (extends :fns ) methods) {})
         :type  type
         :super extends})
      (do
        (println "Clase normal.")
        ;;(println (filter check-if-abstract (extends :fns)))
        (if (re-seq #":Interface" (name (extends :type)))
          (if (clojure.set/subset?
               (clojure.set/difference (set (keys methods)) #{:init})
               (clojure.set/difference (set (keys (extends :fns))) #{:init})
               )
            (throw (Exception. (str "The following abstract methods were not implemented by class `" (name type) "`: "
                                    (clojure.string/join ", "
                                     (map name
                                         (clojure.set/difference
                                          (clojure.set/difference (set (keys (extends :fns))) #{:init})
                                          (clojure.set/difference (set (keys methods)) #{:init})))))))
            )
          )
        {:vars  (or (into (extends :vars) vars)    {})
         :fns   (or (into (extends :fns ) methods) {})
         :type  type
         :super extends}
        )
      )
    ))

(comment
  (defclass <Figura:Abstract> <Obj>
    {:nombre nil
     :color nil}
    {:init (fn [this nombre]
             (this :set :nombre nombre))
     :presentar-figura (fn [this]
                         (println "Hola, yo soy un" (this :nombre)))
     :calc-perimetro (fn [])
     :calc-area (fn [])}
    ))

(comment
  (defclass <Circulo> <Figura:Abstract>
    {}
    {}))

(comment
  (do
    (let [f1 (future
               (def coco 20))
          f2 (future
               (Thread/sleep 2000)
               (def coco 30)
               (println "Esto debería imprimir 30 dos veces: " coco))]
      
      (str @f1
           @f2))
    ))

(comment
  ((new+ <Circulo> "Circulito") :presentar-figura)

  (new+ <Figura:Abstract>)
  (new+ <Circulo> <Figura:Abstract>)
  (new+ <Circulo>)
  (new+ <Stack> 5))

;;(new+ <SerVivo:Interface>)

(comment
  (defclass <SerVivo:Interface> <Obj>
    {}
    {:comer (fn [this])
     :reproducirse (fn [this])
     :excretar (fn [this])
     :respirar (fn [this])
     :morir (fn [this])
     }
    ))

(comment
  (defclass <Planta> <SerVivo:Interface>
    {}
    {:comer (fn [this]
              (println "Agarro nutrientes de la tierrita."))
     :reproducirse (fn [this]
                     (println "Echo esporitas o lo que sea que haga para reproducirme."))
     :excretar (fn [this]
                 (println "Saco oxígeno para que respires"))
     :respirar (fn [this]
                 (println "Absorbo CO2, asumiendo que eso respiro."))
     :morir (fn [this]
              (println "Me seco."))
     :morir2 (fn [this]
               (println "Me seco."))}))

;; methods

;; To Do

(defmacro defclass
  "Every CljOS class should extend another.
   Extend <Obj> if none other is applicable."
  [nombre extends vars methods]
  (when (re-seq #":Interface" (name nombre))
    (dorun (map check-if-abstract methods)))
  `(def ~nombre
     (~make-class (quote ~nombre)
      ~extends
      ~vars ~methods)))

(def <Obj*>
  {:vars  {}
   :fns   {:init (fn [_])}
   :type  '<Obj*>
   :super nil})

(defclass <Obj> <Obj*> {} {})

;;-----Utility fn(s) and macro(s)------------------
(defn of-class? 
  "Returns true if obj is a hash-map with all and only 
   the keys required for it to qualify as an object of 
   the given CljOS class."
  [obj class-name]
  (= (set (keys (class-name :vars)))
     (set (keys obj))))

(defmacro doto+
  "Like \"doto\", but for CljOS objects.
   Returns the value of the last expression."
  [x & forms]
  (let [gx (gensym)]
    `(let [~gx ~x]
       ~@(map (fn [f]
                (if (seq? f)
                  `(~gx ~(first f) ~@(next f))
                  `(~gx ~f)))
              forms))))

;;(new+ <Vehiculo>)

;;-----Object instantiation------------------------

(defn new+
  "Instantiates a new CljOS object, which is a closure
   with access to a set of methods, and *mutable* state." 
  [class-name & args]

  (if (re-seq #":Interface" (name (class-name :type)))
    (throw (Exception. (str "Cannot instantiate interface `" (name (class-name :type)) "`"))))
  
  (if (re-seq #":Abstract" (name (class-name :type)))
    (throw (Exception. (str "Cannot instantiate abstract class `" (name (class-name :type)) "`"))))
  
  (let [state (atom (class-name :vars))
        fns   (class-name :fns)
        this  (fn this* [method & argv]
                (case method
                                        ;special keywords
                  :type  (class-name :type)
                  :state @state
                  :super (let [[method & args] argv]
                           (apply (-> class-name :super :fns method) 
                                  this* args))
                  :set   (let [[var val] argv]
                           (if (contains? @state var)
                             (swap! state assoc var val)
                             (throw (Exception. (str var " undefined in class " (class-name :type) ".")))))
                  :setf  (let [[var f & args] argv]
                           (this* :set var
                                  (apply f (@state var) args)))
                  :swap  (let [[f & args] argv
                               new-val    (apply f @state args)]
                           (if (of-class? new-val class-name)
                             (swap! state (fn [_] new-val))
                             (throw (Exception. (str new-val " is not a valid object of class " (class-name :type) ".")))))
                                        ;first check if it's a method
                                        ;if not, treat it as a property
                  (if (contains? fns method)
                    (apply (fns method) this* argv)
                    (if (contains? @state method)
                      (let [var (@state method)
                            [f & args] argv]
                        (if (nil? f) var
                            (apply f var args)))
                      (throw (Exception. (str method " undefined in class " (class-name :type) ".")))))))]
                                        ;call constructor, and return the object
    (apply (fns :init) this args)
    this))

;;(new+ <SerVivo:Interface>)

;;=======================;;
;; Código hecho en clase ;;
;;=======================;;

(defn =class?
  "Esta función la hicimos en el salón.
  Compara un objeto con una clase y determina si
  el objeto es de esa clase."
  [obj class]
  (= (obj :type)
     (class :type)))

;; Código de ejemplo del repositorio de GitHub de
;; la librería que bajamos.

(defclass <Stack> <Obj>
  {:seq '()
   :size 0}

  {:init (fn [this size]
           (this :set :size size))

   :push (fn [this x]
           (if (< (this :seq count) (this :size))
             (this :setf :seq conj x)
             (throw (Exception. "Stack full!"))))

   :pop (fn [this]
          (if (> (this :seq count) 0)
            (let [x (this :seq first)]
              (this :setf :seq pop)
              x)
            (throw (Exception. "Stack empty!"))))})

(def s (new+ <Stack> 3))

(s :seq)    ;=> ()
(s :push 1) ;=> {:seq (1), :size 3}
(s :push 2) ;=> {:seq (2 1), :size 3}
(s :push 3) ;=> {:seq (3 2 1), :size 3}
(s :pop)    ;=> 3
(s :state)  ;=> {:seq (2 1), :size 3}

(doto+ (new+ <Stack> 3)
       (:push 1)
       (:push 2)
       (:push 3)
       :pop :state)  ;=> {:seq (2 1), :size 3}

(comment
  (defclass <Animal:> <Obj>
    {:abstract false}

    {:prop1 10
     :prop2 20}
    
    {:meth1 (fn [_])
     :meth2 (fn [_])}))

(defclass <Vehiculo> <Obj>
  {:año nil
   :color nil
   :marca nil}
  {:init (fn [this año color marca]
           (this :set :año año)
           (this :set :color color)
           (this :set :marca marca))
   :desplazarse (fn [this]
                  "Me estoy desplazando.")
   :autodestruccion (fn [this]
                      (println "Boom!"))})

(comment
  (defclass <LaFerrari> <Vehiculo>
    {}
    {:desplazarse (fn [this]
                    "Me desplazo más rápido.")})

  (defclass <Spark> <Vehiculo>
    {}
    {:desplazarse (fn [this]
                    "Me desplazo más lento.")})

  (defclass <Persona> <Obj>
    {}
    {:admirar-vehiculo (fn [this vehiculo]
                         (case (vehiculo :type)
                           <Vehiculo> (do )
                           <LaFerrari> "Casate conmigo."
                           <Spark> "Meh."))})

  (def ferra (new+ <LaFerrari> 2017 "Rojo" "PussyDestroyer"))
  (def ferra2 (new+ <LaFerrari> 2017 "Rojo" "PussyWagon"))
  (def micarro (new+ <Spark> 2014 "Plateado" "Mi Carro"))
  (micarro :desplazarse)

  (def Amaury (new+ <Persona>))
  (Amaury :admirar-vehiculo micarro)
  (Amaury :admirar-vehiculo ferra)

  (def lambo (new+ <Vehiculo> 2017 "Negro" "Lamborghini"))
  (lambo :desplazarse)
  (lambo :autodestruccion))





;;; práctica del 31 de octubre

(defclass <SerVivo> <Obj>
  {:nombre ""
   :edad 0
   :hambre 0}
  {:init (fn [this nombre edad]
           (this :set :nombre nombre)
           (this :set :edad edad)
           (this :set :hambre (+ 1 (rand-int 10))))
   :comer (fn [this obj]
            (println (str "Me como al "
                          (obj :type)
                          " que tiene "
                          (obj :edad)
                          " años")))})

(def ser-vivo (new+ <SerVivo> "Chilorio" 20))
(ser-vivo :comer animaleiro)


(def animaleiro (new+ <Animal> "Animaleiro." 30))
(animaleiro :type)

(defclass <Animal> <SerVivo>
  {:x 0
   :y 0
   :esperanza-de-vida 10
   :aguante-de-hambre 20
   :_limite 4
   :_eaten? false
   }
  {
   :*mensaje-muerto (fn [this]
                      (println "Muerto"))
   :*incrementar-hambre (fn [this]
                          (this :set :hambre (inc (this :hambre))))
   :comer (fn [this servivo]
            (if (not (this :dead?))
              (if (servivo :dead?)
                (println "Eewwwww!11")
                (do (servivo :set :_eaten? true)
                    (case (name (servivo :type))
                      "<Planta>" (println "No me lo puedo comer.")
                      "<Animal>" (println "Yummy."))))))
   :mover (fn [this direccion]
            (if (this :dead?)
              (this :*mensaje-muerto)
              (do
                (case direccion
                  :norte (if (> (this :y) (this :_limite))
                           (this :set :y (dec (this :y)))
                           (this :set :y (inc (this :y))))
                  :sur (if (< (this :y) (- (this :_limite)))
                           (this :set :y (inc (this :y)))
                           (this :set :y (dec (this :y))))
                  :este (if (> (this :x) (this :_limite))
                           (this :set :x (dec (this :x)))
                           (this :set :x (inc (this :x))))                  
                  :oeste (if (< (this :x) (- (this :_limite)))
                           (this :set :x (inc (this :x)))
                           (this :set :x (dec (this :x))))
                  (this :set :x (dec (this :x))))
                (this :set :hambre (inc (this :hambre))))))
   :dead? (fn [this]
             (if (or (>= (this :edad) (this :esperanza-de-vida))
                     (>= (this :hambre) (this :aguante-de-hambre))
                     (this :_eaten?))
               true
               false))
   :cumpleaños (fn [this]
                 (if (this :dead?)
                   (this :*mensaje-muerto)
                   (this :set :edad (inc (this :edad)))))
   }
  )

(def ardilla (new+ <Animal> "Alvin" 5))
(def chango (new+ <Animal> "Harambe" 7))
(def plantita (new+ <Planta> "Hierbabuena" 7))

(chango :comer ardilla)
(ardilla :comer plantita)
(ardilla :mover :norte)

(def animales (map (fn [num]
                     (new+ <Animal> (str "Animal" num)
                           (rand-int 5)))
                   (range 10)))

(dorun
 (map (fn [animal]
        (animal :mover (case (rand-int 4)
                         0 :norte
                         1 :sur
                         2 :este
                         3 :oeste))
        (map (fn [a]
               (if (not= (animal :nombre)
                         (a :nombre))
                 (if (and (= (animal :x) (a :x))
                          (= (animal :y) (a :y)))
                   (animal :comer a))
                 )) animales)
        )
      animales))

(dorun
 (map (fn [co]
        (println (str (co :nombre) "\t"
                      "x: " (co :x) "\ty:" (co :y)
                      "\tMuerto? "(co :dead?))))
      animales))

(chango :comer ardilla)
(chango :comer plantita)

(ardilla :type)

:keyword

(chango :edad)
(chango :hambre)
(chango :*mensaje-muerto)
(ardilla :cumpleaños)
(chango :mover :oeste)

((new+ <Animal> "Hola" 50)
 :mover-norte 50)

(get {:atributo1 50
      :atributo2 100} :atributo3)

(defclass <Planta> <SerVivo>
  {}
  {})

(defclass <Caracol> <Animal>
  {}
  {})

(defclass <Saltamontes> <Animal>
  {}
  {})

(defclass <Paloma> <Animal>
  {}
  {})

(defclass <Musaraña> <Animal>
  {}
  {})

(defclass <Sapo> <Animal>
  {}
  {})

(defclass <Halcón> <Animal>
  {}
  {})




