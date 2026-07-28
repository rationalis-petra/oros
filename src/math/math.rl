(module math
  (import
    ;; Base modules
    (prelude :all)

    (data :all))

  (export
    Vec2))


(def Vec2 Family [A] Struct [.x A] [.y A])
