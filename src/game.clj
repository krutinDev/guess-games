;; --- "Глобальное" состояние через атомы ---
(def ^:private low    (atom nil))   ; текущая нижняя граница
(def ^:private high   (atom nil))   ; текущая верхняя граница
(def ^:private cur    (atom nil))   ; текущая попытка (угадываемое число)
(def ^:private ready? (atom false)) ; запущена ли игра

(defn- mid
  "Безопасная середина отрезка [a,b]."
  [a b]
  (+ a (quot (- b a) 2)))

(defn- reset-range!
  "Установить диапазон и первую попытку."
  [l h]
  (reset! low l)
  (reset! high h)
  (reset! cur (mid l h)))

(defn start
  "Начать новую игру в диапазоне [n, m] (порядок не важен).
   Возвращает строку-индикатор готовности."
  [n m]
  (let [l (min n m)
        h (max n m)]
    (when (= l h)
      (throw (ex-info "Диапазон должен содержать больше одного числа." {:low l :high h})))
    (reset! ready? true)
    (reset-range! l h)
    "Я готов..."))

(defn guess-my-number
  "Вернуть текущую попытку (число, которое я считаю правильным)."
  []
  (if-not @ready?
    "Сначала вызовите (start n m)."
    @cur))

(defn smaller
  "Сообщить программе, что задуманное число МЕНЬШЕ текущей попытки.
   Возвращает новую попытку."
  []
  (if-not @ready?
    "Сначала вызовите (start n m)."
    (do
      (when (<= @cur @low)
        (throw (ex-info "Противоречие: меньше уже некуда." {:low @low :cur @cur})))
      (reset! high (dec @cur))
      (when (< @high @low)
        (throw (ex-info "Нет решения в текущем диапазоне (противоречивые ответы?)."
                        {:low @low :high @high})))
      (reset! cur (mid @low @high))
      @cur)))

(defn bigger
  "Сообщить программе, что задуманное число БОЛЬШЕ текущей попытки.
   Возвращает новую попытку."
  []
  (if-not @ready?
    "Сначала вызовите (start n m)."
    (do
      (when (>= @cur @high)
        (throw (ex-info "Противоречие: больше уже некуда." {:high @high :cur @cur})))
      (reset! low (inc @cur))
      (when (< @high @low)
        (throw (ex-info "Нет решения в текущем диапазоне (противоречивые ответы?)."
                        {:low @low :high @high})))
      (reset! cur (mid @low @high))
      @cur)))