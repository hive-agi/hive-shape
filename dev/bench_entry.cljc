(require '[hive-shape.kernel.bench :as b])
(let [args *command-line-args*]
  (println "checksum" (b/run (slurp (first args)) (parse-long (second args)))))
