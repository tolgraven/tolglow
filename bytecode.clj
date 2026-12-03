(require '[clojure.java.io :as io])
(import '[clojure.asm ClassReader ClassVisitor MethodVisitor Opcodes])
(let [classes (first *command-line-args*)
      opcodes (into {} (map #(vector (.getInt (.getField Opcodes %) nil) %))
                    ["ISUB" "IADD" "IINC" "LADD" "LSUB" "DADD" "DSUB" "DMUL" "DALOAD" "LCMP"
                     "IF_ICMPEQ" "IF_ICMPNE" "IFEQ" "IFNE"])]
  (doseq [class ["tolglow/audio/shape$difference" "candidate/shape$difference"]]
    (println class)
    (with-open [class-bytes (io/input-stream (io/file classes (str class ".class")))]
      (.accept (ClassReader. ^java.io.InputStream class-bytes)
               (proxy [ClassVisitor] [Opcodes/ASM5]
                 (visitMethod [_ method _ _ _]
                   (when (= "invokeStatic" method)
                     (proxy [MethodVisitor] [Opcodes/ASM5]
                       (visitInsn [code] (when-let [name (opcodes code)] (println name)))
                       (visitJumpInsn [code _] (when-let [name (opcodes code)] (println name)))
                       (visitIincInsn [index increment] (println "IINC" index increment))
                       (visitMethodInsn [_ owner method signature _] (println owner method signature))))))
               0))))
