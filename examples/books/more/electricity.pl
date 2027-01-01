% What the text of the book says and the reading of it left out, put in by hand with the book's words.
:- solver(lost_volts(lost_volts:"V", current:"A", internal_resistance:"ohm"),
    formula("lost_volts = current * internal_resistance"))
  @ stated("The quantity Ir is called the lost volts.", "electricity").
:- solver(lost_volts_by_emf(lost_volts:"V", emf:"V", potential_difference:"V"),
    formula("lost_volts = emf - potential_difference"))
  when holds("the potential difference is the one at the ends of the battery of that EMF")
  @ stated("V=E-Ir The quantity Ir is called the lost volts.", "electricity").
