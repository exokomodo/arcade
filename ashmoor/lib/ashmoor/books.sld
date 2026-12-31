;; Books, as things of (ashmoor items). Reading one that has a skill teaches a point of it, once.
(define-library (ashmoor books)
  (export book-catalog book? book-text book-skill)
  (import (scheme base) (scheme cxr))
  (begin
    ;; (id name value skill text), where the skill is #f if all it holds is talk.
    ;; Names and stories are placeholders, like the rest of the lore.
    (define pages
      '((keeping-a-hearth "On Keeping a Hearth" 40 restoration
         "Bank the coals before you sleep and they will be there when you wake. A body is no different. Cover the wound, keep the warmth in, and do not poke at it to see how it is doing. My teacher said that half of mending is patience, and that the other half is also patience. Lay the hand flat. Breathe out as you would on an ember. If it glows, stop there, and let it do its own work.")
        (nine-honest-cuts "Nine Honest Cuts" 45 blade
         "The first cut is the one you do not make. Stand where he must step over something to reach you. The second is the draw, which should be dull to watch. The third through the eighth are all the same cut, and I have only counted them apart to fill the page. Edge forward, wrist straight, and let the hip do it. The ninth is for when you are tired, and it is the one you should practice.")
        (seams-and-sinew "Seams and Sinew" 50 grafting
         "Wet sinew shrinks as it dries. Bind loose and it will be tight by morning; bind tight and it will be broken by noon. Seat the tang while the gullet is still warm, or it will not close on it. If the jaw turns the wrong way, let it. It knows better than you which way it chews. Wash the hands twice, and then once more before eating.")
        (what-the-peat-gives "What the Peat Gives" 45 alchemy
         "Grave moss is gathered from the north side, where it is dark, and iron thistle with a gloved hand and an apology. Steep, do not boil. What boils is angry, and an angry draught is only good for selling to people you dislike. Two things that share a virtue will bring it out in each other. Two that share a vice will do the same, so taste with the tip of the tongue, and sit down first.")
        (walking-unheard "Walking Unheard" 45 sneak
         "They do not hear you. They hear the thing you stepped on. So look at the ground, and let them look at whatever they like. Heel first on stone, toe first on ash. Stop when they stop. A man who has heard nothing for ten breaths decides that there was nothing, and is pleased with himself for deciding it. That is when you go past.")
        (tomas-letters "Letters to Tomas" 8 #f
         "Brother. The bread is on the sill, as you did not come in for it. They say you were seen on the south side again, sitting on the barrow step with your lamp out. I know you hear something down there. We all hear something; it is the wind in the stones, and it has been the wind for as long as there have been stones. Come home and I will not ask about it. I have kept your bowl.")
        (falling-buttons "A Count of Falling Buttons" 12 #f
         "First night: two, both to the west. Second night: cloud. Third night: seven, one of which went back up. I have shown these figures to several people and they have asked after my health. Eleventh night: none, but the bog was brighter than it should have been, and it was humming in three. I am resolved to go and look. If this book is found on the shelf, I have come back and there was nothing to add.")
        (ash-almanac "The Ash-Road Almanac" 10 #f
         "Shops open at six and close at eight in the evening, and knocking will not change it. The kiln is not lit, whatever you may have seen. Do not sleep in the open beyond the last house. If you must, sleep badly, as those who sleep well are found later. The dead lie down at sunrise. Rats do not. On the Salt Strand, count the ribs as you go in, and again as you come out.")))

    (define book-catalog
      (map (lambda (p)
             (list (cons 'id (car p)) (cons 'name (cadr p)) (cons 'kind 'book) (cons 'weight 1.0) (cons 'value (caddr p))))
           pages))

    (define (book? thing)
      (and (pair? thing) (equal? (assq 'kind thing) '(kind . book)) (page thing) #t))
    (define (page book) (assq (cdr (assq 'id book)) pages))
    (define (book-skill book) (cadddr (page book)))
    (define (book-text book) (list-ref (page book) 4))))
