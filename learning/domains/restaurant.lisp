;;; The examples of restaurant.csv of aima-data (see restaurant-multivalued.lisp).

(setq *examples* (read-restaurant-examples #'restaurant-multivalued-value))

(setq *attributes*
'((alternate yes no)
  (bar yes no)
  (fri/sat yes no)
  (hungry yes no)
  (patrons None Some Full)
  (price D DD DDD)
  (raining yes no)
  (reservation yes no)
  (type French Italian Thai Burger)
  (waitestimate 0 10 30 60)))

(setq *goal* '(willwait yes no))

(defvar *target*)

(setq *target*
    '((patrons none some full)
      (none . no)
      (some . yes)
      (full 
       (waitestimate 60 30 10 0)
       (60 . no)
       (30
	(alternate yes no)
	(yes
	 (fri/sat yes no)
	 (no . no)
	 (yes . yes))
	(no
	 (reservation yes no)
	 (no 
	  (bar yes no)
	  (no . no)
	  (yes . yes))
	 (yes . yes)))
       (10
	(hungry yes no)
	(no . yes)
	(yes
	 (alternate yes no)
	 (no . yes)
	 (yes
	  (raining yes no)
	  (no . no)
	  (yes . yes))))
       (0 . yes))))

