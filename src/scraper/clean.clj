(ns scraper.clean)

(def rules
  [{:table :fighter-fights :column :age      :low 15  :high 55  :reason "an age from a wrong date of birth"}
   {:table :fighter-fights :column :weigh-in :low 100 :high 450 :reason "a weigh-in that cannot be in pounds"}
   {:table :fights         :column :duration :low 1   :high nil :reason "a finished fight that lasted 0 seconds"}])

(defn valid?
  [{:keys [low high]} value]
  (and (or (nil? low) (<= low value))
       (or (nil? high) (<= value high))))

(defn breaks?
  [{:keys [column] :as rule} row]
  (let [value (get row column)]
    (and (some? value) (not (valid? rule value)))))

(defn clean-row
  [table-rules row]
  (reduce (fn [row {:keys [column] :as rule}]
            (if (breaks? rule row)
              (assoc row column nil)
              row))
          row
          table-rules))

(defn clean
  [rules data]
  (reduce-kv (fn [data table table-rules]
               (update data table (partial mapv (partial clean-row table-rules))))
             data
             (group-by :table rules)))

(defn range-text
  [{:keys [low high]}]
  (cond
    (and low high) (str low "-" high)
    low            (str "at least " low)
    high           (str "at most " high)))

(defn report
  [rules data]
  (for [{:keys [table column reason] :as rule} rules
        :let [rows (filter (partial breaks? rule) (get data table))]]
    {:table   table
     :column  column
     :valid   (range-text rule)
     :cleaned (count rows)
     :fights  (vec (distinct (map :fight-id rows)))
     :reason  reason}))
