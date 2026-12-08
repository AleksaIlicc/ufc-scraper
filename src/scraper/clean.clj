(ns scraper.clean)

(def rules
  [{:table :fighter-fights :column :age      :low 15  :high 55  :reason "an age from a wrong date of birth"}
   {:table :fighter-fights :column :weigh-in :low 100 :high 450 :reason "a weigh-in that cannot be in pounds"}
   {:table :fights         :column :duration :low 1   :high nil :reason "a finished fight that lasted 0 seconds"}])

(defn valid?
  [{:keys [low high]} value]
  (and (or (nil? low) (<= low value))
       (or (nil? high) (<= value high))))

(defn clean-row
  [table-rules row]
  (reduce (fn [row {:keys [column] :as rule}]
            (let [value (get row column)]
              (if (and (some? value) (not (valid? rule value)))
                (assoc row column nil)
                row)))
          row
          table-rules))

(defn clean
  [rules data]
  (reduce-kv (fn [data table table-rules]
               (update data table (partial mapv (partial clean-row table-rules))))
             data
             (group-by :table rules)))
