;;;======================================================
;;;   Movie Recommendation Expert System
;;;     Corrected version for CLIPS 6.4
;;;======================================================

(deftemplate preference
   (slot name (type SYMBOL))
   (slot value (type SYMBOL) (allowed-symbols yes no))
)

(deftemplate recommendation
   (slot text (type STRING))
)

;;; DEFFUNCTIONS

(deffunction ask-question (?question $?allowed-values)
   (printout t ?question)
   (bind ?answer (read))
   (if (lexemep ?answer) 
       then (bind ?answer (lowcase ?answer)))
   (bind ?valid? FALSE)
   (while (not ?valid?) do
      (bind ?valid? FALSE)
      (bind ?i 1)
      (while (<= ?i (length$ ?allowed-values)) do
         (if (eq ?answer (nth$ ?i ?allowed-values))
            then (bind ?valid? TRUE))
         (bind ?i (+ ?i 1)))
      (if (not ?valid?) then
         (printout t ?question)
         (bind ?answer (read))
         (if (lexemep ?answer) 
             then (bind ?answer (lowcase ?answer)))))
   ?answer)

(deffunction yes-or-no-p (?question)
   (bind ?response (ask-question ?question yes no y n))
   (if (or (eq ?response yes) (eq ?response y))
       then yes 
       else no))

;;; QUERY RULES
;;; Проверяем отсутствие факта с данным именем (неважно, yes или no)

(defrule determine-sci-fi ""
   (not (preference (name sci-fi)))
   (not (recommendation))
   =>
   (assert (preference (name sci-fi) (value (yes-or-no-p "Do you like science fiction (yes/no)? ")))))

(defrule determine-drama ""
   (not (preference (name drama)))
   (not (recommendation))
   =>
   (assert (preference (name drama) (value (yes-or-no-p "Do you like dramas (yes/no)? ")))))

(defrule determine-comedy ""
   (not (preference (name comedy)))
   (not (recommendation))
   =>
   (assert (preference (name comedy) (value (yes-or-no-p "Do you like comedies (yes/no)? ")))))

(defrule determine-action ""
   (not (preference (name action)))
   (not (recommendation))
   =>
   (assert (preference (name action) (value (yes-or-no-p "Do you like action movies (yes/no)? ")))))

(defrule determine-horror ""
   (not (preference (name horror)))
   (not (recommendation))
   =>
   (assert (preference (name horror) (value (yes-or-no-p "Do you like horror movies (yes/no)? ")))))

(defrule determine-romance ""
   (not (preference (name romance)))
   (not (recommendation))
   =>
   (assert (preference (name romance) (value (yes-or-no-p "Do you like romance movies (yes/no)? ")))))

(defrule determine-space ""
   (not (preference (name space)))
   (not (recommendation))
   =>
   (assert (preference (name space) (value (yes-or-no-p "Do you like movies set in space (yes/no)? ")))))

(defrule determine-visuals ""
   (not (preference (name visuals)))
   (not (recommendation))
   =>
   (assert (preference (name visuals) (value (yes-or-no-p "Do you appreciate great visual effects (yes/no)? ")))))

(defrule determine-thoughtful ""
   (not (preference (name thoughtful)))
   (not (recommendation))
   =>
   (assert (preference (name thoughtful) (value (yes-or-no-p "Do you want a movie that makes you think (yes/no)? ")))))

(defrule determine-psychological ""
   (not (preference (name psychological)))
   (not (recommendation))
   =>
   (assert (preference (name psychological) (value (yes-or-no-p "Do you like psychological tension (yes/no)? ")))))

(defrule determine-twist ""
   (not (preference (name twist)))
   (not (recommendation))
   =>
   (assert (preference (name twist) (value (yes-or-no-p "Do you like unexpected plot twists (yes/no)? ")))))

(defrule determine-family ""
   (not (preference (name family)))
   (not (recommendation))
   =>
   (assert (preference (name family) (value (yes-or-no-p "Do you prefer family-friendly movies (yes/no)? ")))))

(defrule determine-violence ""
   (not (preference (name violence)))
   (not (recommendation))
   =>
   (assert (preference (name violence) (value (yes-or-no-p "Do you mind violent scenes (yes/no)? ")))))

(defrule determine-adventure ""
   (not (preference (name adventure)))
   (not (recommendation))
   =>
   (assert (preference (name adventure) (value (yes-or-no-p "Do you like adventure movies (yes/no)? ")))))

(defrule determine-fantasy ""
   (not (preference (name fantasy)))
   (not (recommendation))
   =>
   (assert (preference (name fantasy) (value (yes-or-no-p "Do you like fantasy movies (yes/no)? ")))))

(defrule determine-crime ""
   (not (preference (name crime)))
   (not (recommendation))
   =>
   (assert (preference (name crime) (value (yes-or-no-p "Do you like crime movies (yes/no)? ")))))

(defrule determine-dark-humor ""
   (not (preference (name dark_humor)))
   (not (recommendation))
   =>
   (assert (preference (name dark_humor) (value (yes-or-no-p "Do you like dark humor (yes/no)? ")))))

(defrule determine-cyberpunk ""
   (not (preference (name cyberpunk)))
   (not (recommendation))
   =>
   (assert (preference (name cyberpunk) (value (yes-or-no-p "Do you like cyberpunk aesthetics (yes/no)? ")))))

(defrule determine-mystery ""
   (not (preference (name mystery)))
   (not (recommendation))
   =>
   (assert (preference (name mystery) (value (yes-or-no-p "Do you like mystery and suspense (yes/no)? ")))))

;;; RECOMMENDATION RULES

(defrule interstellar
   (preference (name sci-fi) (value yes))
   (preference (name space) (value yes))
   (preference (name drama) (value yes))
   (preference (name visuals) (value yes))
   (preference (name thoughtful) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Interstellar (2014) – Epic space drama with stunning visuals and deep themes."))))

(defrule inception
   (preference (name psychological) (value yes))
   (preference (name twist) (value yes))
   (preference (name drama) (value yes))
   (preference (name visuals) (value yes))
   (preference (name action) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Inception (2010) – Mind-bending psychological thriller with a brilliant twist."))))

(defrule intouchables
   (preference (name comedy) (value yes))
   (preference (name drama) (value yes))
   (preference (name family) (value yes))
   (not (preference (name violence) (value yes)))
   (not (preference (name horror) (value yes)))
   (not (recommendation))
   =>
   (assert (recommendation (text "The Intouchables (2011) – Heartwarming and funny French comedy-drama."))))

(defrule shawshank
   (preference (name drama) (value yes))
   (preference (name thoughtful) (value yes))
   (not (preference (name violence) (value yes)))
   (not (preference (name horror) (value yes)))
   (not (preference (name comedy) (value yes)))
   (not (recommendation))
   =>
   (assert (recommendation (text "The Shawshank Redemption (1994) – Classic drama about hope and friendship."))))

(defrule pulp_fiction
   (preference (name crime) (value yes))
   (preference (name dark_humor) (value yes))
   (preference (name twist) (value yes))
   (preference (name violence) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Pulp Fiction (1994) – Tarantino's cult classic with brilliant dialogue and nonlinear story."))))

(defrule lala_land
   (preference (name romance) (value yes))
   (preference (name comedy) (value yes))
   (preference (name visuals) (value yes))
   (not (preference (name violence) (value yes)))
   (not (recommendation))
   =>
   (assert (recommendation (text "La La Land (2016) – Colorful musical romance about dreams and love."))))

(defrule fight_club
   (preference (name psychological) (value yes))
   (preference (name twist) (value yes))
   (preference (name violence) (value yes))
   (preference (name drama) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Fight Club (1999) – Dark and provocative thriller with a shocking twist."))))

(defrule harry_potter
   (preference (name fantasy) (value yes))
   (preference (name family) (value yes))
   (preference (name adventure) (value yes))
   (preference (name visuals) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Harry Potter and the Sorcerer's Stone (2001) – Magical adventure for the whole family."))))

(defrule joker
   (preference (name psychological) (value yes))
   (preference (name drama) (value yes))
   (preference (name violence) (value yes))
   (preference (name visuals) (value yes))
   (preference (name thoughtful) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Joker (2019) – Heavy psychological drama about the fall of a man."))))

(defrule easy_a
   (preference (name comedy) (value yes))
   (preference (name romance) (value yes))
   (preference (name family) (value yes))
   (not (preference (name violence) (value yes)))
   (not (recommendation))
   =>
   (assert (recommendation (text "Easy A (2010) – Witty and fun teen comedy with a smart script."))))

(defrule shining
   (preference (name horror) (value yes))
   (preference (name psychological) (value yes))
   (preference (name twist) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "The Shining (1980) – Classic horror masterpiece with an unforgettable atmosphere."))))

(defrule forrest_gump
   (preference (name drama) (value yes))
   (preference (name comedy) (value yes))
   (preference (name family) (value yes))
   (not (preference (name violence) (value yes)))
   (not (recommendation))
   =>
   (assert (recommendation (text "Forrest Gump (1994) – Touching and funny story about life, love and destiny."))))

(defrule matrix
   (preference (name sci-fi) (value yes))
   (preference (name action) (value yes))
   (preference (name visuals) (value yes))
   (preference (name twist) (value yes))
   (preference (name cyberpunk) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "The Matrix (1999) – Revolutionary cyberpunk action with mind-blowing effects."))))

(defrule eternal_sunshine
   (preference (name romance) (value yes))
   (preference (name psychological) (value yes))
   (preference (name drama) (value yes))
   (preference (name twist) (value yes))
   (preference (name thoughtful) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Eternal Sunshine of the Spotless Mind (2004) – Unusual romantic drama about memory and love."))))

(defrule pirates
   (preference (name adventure) (value yes))
   (preference (name fantasy) (value yes))
   (preference (name comedy) (value yes))
   (preference (name family) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Pirates of the Caribbean: The Curse of the Black Pearl (2003) – Fun and spectacular adventure with Jack Sparrow."))))

(defrule silence_of_lambs
   (preference (name horror) (value yes))
   (preference (name psychological) (value yes))
   (preference (name crime) (value yes))
   (preference (name twist) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "The Silence of the Lambs (1991) – Chilling psychological thriller with outstanding performances."))))

(defrule avatar
   (preference (name sci-fi) (value yes))
   (preference (name visuals) (value yes))
   (preference (name fantasy) (value yes))
   (preference (name adventure) (value yes))
   (preference (name space) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Avatar (2009) – Visually stunning story about another world and ecology."))))

(defrule shutter_island
   (preference (name psychological) (value yes))
   (preference (name mystery) (value yes))
   (preference (name twist) (value yes))
   (preference (name drama) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Shutter Island (2010) – Dark psychological thriller with a shocking twist."))))

(defrule rocky
   (preference (name drama) (value yes))
   (preference (name action) (value yes))
   (preference (name family) (value yes))
   (not (preference (name violence) (value yes)))
   (not (recommendation))
   =>
   (assert (recommendation (text "Rocky (1976) – Inspiring story about a boxer who believes in himself."))))

(defrule back_to_future
   (preference (name sci-fi) (value yes))
   (preference (name comedy) (value yes))
   (preference (name adventure) (value yes))
   (preference (name family) (value yes))
   (not (recommendation))
   =>
   (assert (recommendation (text "Back to the Future (1985) – Legendary sci-fi comedy about time travel."))))

(defrule default_movie
   (declare (salience -10))
   (not (recommendation))
   =>
   (assert (recommendation (text "The Lion King (1994) – Classic animated film that almost everyone enjoys."))))

;;; STARTUP AND CONCLUSION RULES

(defrule system-banner ""
   (declare (salience 10))
   =>
   (printout t crlf crlf)
   (printout t "The Movie Recommendation Expert System")
   (printout t crlf crlf)
   (printout t "Answer yes/no to the following questions." crlf)
   (printout t "You may type 'y' for yes and 'n' for no." crlf))

(defrule print-recommendation ""
   (declare (salience 10))
   (recommendation (text ?item))
   =>
   (printout t crlf crlf)
   (printout t "Movie Recommendation:")
   (printout t crlf crlf)
   (format t " %s%n%n%n" ?item))