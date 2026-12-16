ace <- c(
  umxPath(v1m0 = c("a1", "c1", "e1")),
  umxPath("a1", to = "X", values = .6, labels = "a"),
  umxPath("c1", to = "X", values = .3, labels = "c"),
  umxPath("e1", to = "X", values = .5, labels = "e"),
  umxPath(defn = "age"),
  umxPath("def_age", to = "X", values = 0, labels = "b_age"),
  umxPath(v0m. = "X", labels = c("v_X", "m_X"))
)
#@ place a1 60,60 c1 160,60 e1 260,60 X 160,200 def_age 340,200 one 160,320
