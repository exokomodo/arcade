;; What the guilds want done, as rows for (ashmoor factions): duties, which come round again, and errands,
;; which are quests asked only once. Quests that end in a choice at a shrine are in (ashmoor factions).
;; Names and plots are placeholders until the story is settled.
(define-library (ashmoor guild_work)
  (export duty-rows errand-rows)
  (import (scheme base))
  (begin
    ;; (id guild giver rank kind target count rep gold title text), where giver is someone in (ashmoor people)
    ;; and rank the lowest that is asked. The kinds:
    ;;   slay     count of a creature
    ;;   bring    count of a thing (an organ or plant, or mending for potions)
    ;;   visit    a location
    ;;   deliver  word to a member in a settlement
    ;;   steal    count times, with nobody noticing; the target is always #t
    ;;   kill     someone in (ashmoor people)
    (define duty-rows
      '((rout-the-dead hearth-keepers orla 1 slay skeleton 3 8 60 "Rout the Dead"
         "Three of the restless dead are up again, in Vel Aruun or wherever you find them. Lay them down, and do it properly this time.")
        (heather-for-the-hearth hearth-keepers wick 1 bring ember-heather 3 5 20 "Heather for the Hearth"
         "The coals want ember-heather. Three sprigs from the open moor, dry, with the roots left in.")
        (mend-the-menders hearth-keepers wick 2 bring mending 2 6 60 "Mend the Menders"
         "The shelf is short two mending potions. Buy them or brew an excuse, but bring them here.")
        (word-to-orla hearth-keepers sorrel 1 deliver cinderfell 1 6 45 "Hushwick's Tally"
         "Take our count of the graves to the hall in Cinderfell. It is one more than last month, and nobody died.")
        (cold-flues hearth-keepers edda 3 visit (skarn-kiln . 1) 1 9 90 "Look at the Cold Flues"
         "Go down to the Cold Flues in Skarn Kiln and see whether they are still cold. Come back and say so.")
        (knuckles-by-the-bag graft-guild vex 1 bring rib-knuckle 2 6 45 "Knuckles by the Bag"
         "Two rib-knuckles, from rats or thralls. I do not mind which, and neither do they.")
        (moss-for-packing graft-guild nib 1 bring grave-moss 3 5 20 "Moss for Packing"
         "Grave-moss, three handfuls. It keeps a liver fresh for a week and quiet for two.")
        (fresh-maws graft-guild vex 3 slay gulp-hound 3 9 90 "Thin the Hounds"
         "Three gulp-hounds, felled. What you cut out of them is yours. I only want the howling to stop.")
        (stalkers-in-the-dunes graft-guild marl 2 slay chitin-stalker 2 8 80 "Stalkers in the Dunes"
         "Two chitin-stalkers have been at the drying racks. Kill two. They need not be the same two.")
        (a-jar-for-vex graft-guild pinch 1 deliver cinderfell 1 6 45 "A Jar for Vex"
         "Carry this jar to the hall in Cinderfell. Do not shake it, and if it speaks, do not agree to anything.")
        (count-the-catacombs deep-watchers soren 1 visit (vel-aruun . 2) 1 8 60 "Count the Catacombs"
         "Stand in the Whispering Catacombs, count the doors, and come back. Do not write the number down until you are out.")
        (lanterns-from-the-bog deep-watchers taper 1 bring bog-lantern 3 5 20 "Lanterns from the Bog"
         "Three bog-lanterns, picked while lit. We put them in the windows so that it knows we are awake.")
        (close-an-eye deep-watchers soren 3 slay ocular-sentinel 2 9 90 "Close an Eye"
         "Two ocular sentinels are watching us watch. Close them.")
        (sing-less deep-watchers hark 2 slay pale-choirist 2 8 80 "Fewer Voices"
         "The choir was two voices louder at the new moon. Make it two quieter.")
        (the-hushwick-chart deep-watchers mim 1 deliver cinderfell 1 6 45 "The Hushwick Chart"
         "Take this chart to the hall in Cinderfell, folded. If it has more rooms when you arrive, say so.")

        (keep-the-edge iron-oath gritta 1 bring iron-thistle 3 5 20 "Keep the Edge"
         "Iron-thistle, three heads. We scour the mail with it. Gloves are for people who have not taken the oath.")
        (morning-orders iron-oath corin 1 deliver cinderfell 1 6 45 "Morning Orders"
         "Run these orders to the hall in Cinderfell. They were written yesterday, so you are already late.")
        (hold-the-road iron-oath harl 2 slay gulp-hound 2 8 80 "Hold the Road"
         "Two gulp-hounds, off the road and off their feet. Somebody pays us by the pair.")
        (wash-the-lenses glass-college quill 1 bring bog-lantern 2 5 20 "Wash the Lenses"
         "Two bog-lanterns. The sap cleans glass, and nothing else in this building cleans anything.")
        (returned-with-notes glass-college lark 1 deliver cinderfell 1 6 45 "Returned With Notes"
         "Take this essay back to the hall in Cinderfell. My notes are longer than it was. Do not read them aloud indoors.")
        (take-the-temperature glass-college ysolde 2 visit (skarn-kiln . 2) 1 9 80 "Take the Temperature"
         "Stand in the Drowned Hearth under Skarn Kiln until you know whether you are hot or cold. Then tell me, in one word.")
        (daily-practice quiet-hands nobody-much 1 steal #t 1 6 25 "Daily Practice"
         "Take one thing from someone, and have nobody see or hear it. I do not want the thing. I want the nobody.")
        (a-parcel-for-may quiet-hands button 1 deliver cinderfell 1 6 45 "A Parcel for Maybe"
         "Walk this to the house in Cinderfell. If a guard asks, it is a cheese. If they are hungry, run.")
        (busy-fingers quiet-hands may 2 steal #t 2 8 60 "Busy Fingers"
         "Two things out of two pockets, or off two shelves, and not a head turned. Keep them. Sell them to us.")
        (stock-the-shelves salt-company tally 1 bring ember-heather 3 5 25 "Stock the Shelves"
         "Three sprigs of ember-heather. We buy at one mark, sell at four, and call the difference weather.")
        (the-weekly-books salt-company oakum 1 deliver cinderfell 1 6 45 "The Weekly Books"
         "These go to the Counting House in Cinderfell. They balance. Please do not let anybody lean on them.")
        (clear-the-carts salt-company brisk 2 slay chitin-stalker 2 8 85 "Clear the Carts"
         "Two chitin-stalkers are sitting on our carts. Remove them. The carts are worth more than the salt.")
        (a-card-of-thanks last-courtesy tidy 1 deliver cinderfell 1 6 45 "A Card of Thanks"
         "A card for the house in Cinderfell, from a grateful widow. She was not one when she wrote to us first.")
        (moss-for-the-floor last-courtesy lint 1 bring grave-moss 3 5 20 "Moss for the Floor"
         "Three handfuls of grave-moss, for under the boards. Our guests complain of footsteps, and we complain of guests.")
        (keep-in-practice last-courtesy solace 2 slay skeleton 2 8 70 "Keep in Practice"
         "Two of the restless dead, please. They have done it once already and will not make a fuss.")))

    ;; The same, and then what is said when it is done.
    (define errand-rows
      '((bedding-for-the-dead hearth-keepers sorrel 1 bring grave-moss 2 5 40 "Bedding for the Dead"
         "Old Pewter has kicked off his stone twice this week. He says the ground is hard. Bring two handfuls of grave-moss and we will try kindness."
         "He has gone quiet. Either he is comfortable, or he is thinking of something else to ask for.")
        (evensong hearth-keepers edda 2 slay pale-choirist 2 6 90 "Evensong"
         "Two pale choiristers have learned our evening hymn. They sing it well, and that is what frightens the children. Silence them, out in the Grey Acres."
         "Quiet, then. I found myself listening for them. Do not tell Orla.")
        (a-warm-stone hearth-keepers orla 3 visit (mossback-den . 1) 1 7 110 "A Warm Stone"
         "One of our cairn stones was found warm at Mossback, south of here. Go into the den, down to the Green Burrow, and see what it has been lying on."
         "Something asleep, you say, and larger than the den. Then the stone may stay where it is, and so may the something.")
        (brams-confession hearth-keepers bram 3 deliver cinderfell 1 7 80 "Bram's Confession"
         "I let a coal go out. Only for a night, and I lit it again, and nothing came. I wrote it all down. Would you take it to the hall in Cinderfell? I cannot watch her read it."
         "So that was the night the dogs would not come in. Tell Bram he is forgiven. Tell him also to count the graves again.")
        (the-long-way-home hearth-keepers edda 4 slay sunken-thrall 3 9 160 "The Long Way Home"
         "Three sunken thralls have been seen walking inland, slowly, with their hats on. They were parish men. Stop them before they reach their own doors."
         "I knew two of the hats. Thank you. I will tell the families that nobody came, which is the kindest thing I have to tell them.")

        (reading-light graft-guild pinch 1 bring bog-lantern 2 5 40 "Reading Light"
         "Marl works at night and will not have a flame near the jars. Two bog-lanterns, and do not tell her how much they blink."
         "Perfect. She has already accused one of staring.")
        (matched-set graft-guild marl 2 slay gulp-hound 3 6 100 "Matched Set"
         "A gentleman wants three teeth, all alike. Hounds are never alike, so fell three gulp-hounds and I will choose. I will cut. You have a face that hurries."
         "These two will do, and I shall file the third. He will never see it. Nor much else, afterward.")
        (the-guest-list graft-guild osk 3 visit (tollhouse . 1) 1 7 110 "The Guest List"
         "We supplied a hand to somebody at Nobody's Tollhouse, by Nobody's Gate, and it was never paid for. Go in as far as the Long Table and see who is using it."
         "All of them? They pass it around? Then that is a rental, and I shall need a different form.")
        (a-second-stomach graft-guild vex 3 deliver brinehook 1 7 90 "A Second Stomach"
         "This goes to our hall in Brinehook. Keep it warm, keep it fed, and do not sit anywhere that it can reach your lunch."
         "It arrived heavier than the invoice says. Do you still have both gloves? No, keep the other one. It has made its choice.")
        (bright-idea graft-guild marl 4 slay lantern-maw 2 9 170 "Bright Idea"
         "I mean to put a lamp behind a living eye. Two lantern-maws, down in Loper's Mire. The Prime wants to see it work, and I want to see the Prime's face."
         "It works. He saw it, and it saw him, and it blinked first. You may tell people that you were there.")

        (the-missing-sister deep-watchers mim 1 visit (fourth-sister . 1) 1 5 50 "The Missing Sister"
         "Everyone counts three Sisters, west of Cinderfell. I count four, and the fourth has a door. Go in, look at the table, and tell me how many places are set."
         "Four places and three chairs. Then one of them stands. I will put it in the margin, where it cannot see.")
        (ink-that-stays deep-watchers hark 2 bring ash-cap 3 6 70 "Ink That Stays"
         "Our maps have begun to lose rooms. Three ash-caps make an ink that does not forget. Gather them where they grow, and do not count aloud."
         "Good. I have inked the stairs first. If we lose a room now, at least we can leave it.")
        (the-sealed-chart deep-watchers soren 3 deliver hushwick 1 7 90 "The Sealed Chart"
         "Carry this to our hall in Hushwick. The seal is there for you and not for it. If it feels heavier at noon, set it down and look away for a while."
         "Unopened. Good. You would be surprised how many people arrive with one more finger than the chart allows for.")
        (wet-footprints deep-watchers perrin 3 slay sunken-thrall 2 7 110 "Wet Footprints"
         "There are wet footprints on our stairs. They go up. Two sunken thralls, I think, though I never looked. Find two on the moor and send them back down."
         "The stairs are dry this morning. The top one is, anyway. I have not been past the top one.")
        (the-bottom-stair deep-watchers hark 4 visit (marrow-stair . 4) 1 9 180 "The Bottom Stair"
         "The Marrow Stair goes down under The Broken Finger. We have charted three flights, and all three charts end in an apology. Stand at the bottom, in the Marrow, and come back."
         "It is warm, and it moved when you did. Then it is not a stair. I will tell the others gently. We have been walking down a throat, or a finger, and I am hoping for the finger.")

        (rats-in-the-stores iron-oath gritta 1 slay rat 4 6 40 "Rats in the Stores"
         "Something ate the oath. The parchment one. Four barrow rats, anywhere on the Cinder Moor, and I will write it out again from memory."
         "Four. That is the oath avenged. I have written it out, and I think we now promise less than we did.")
        (dented-dispatch iron-oath corin 1 deliver cinderfell 1 5 50 "Dented Dispatch"
         "This dispatch stopped an arrow last week, so it has a hole through the important part. Take it to the hall in Cinderfell, and look confident."
         "\"Send no more\", and then a hole. No more what? We will assume the best, and send everything.")
        (thistle-for-the-shields iron-oath mudge 1 bring iron-thistle 2 5 45 "Thistle for the Shields"
         "Two iron-thistles to line the shield straps. It keeps a new recruit from resting an arm on them. You will understand on the first day."
         "That is the way. Try yours on. Yes. Everybody makes that noise.")
        (the-baying iron-oath harl 2 slay gulp-hound 3 10 110 "The Baying"
         "Heatherback has hired us to stop the baying. Three gulp-hounds. They paid for five, so if you should lose count, lose it upward."
         "They say they can sleep now. They say that the quiet is worse. We do not give refunds for quiet.")
        (shell-drill iron-oath thessaly 2 slay chitin-stalker 3 10 120 "Shell Drill"
         "Every sworn arm fells three chitin-stalkers on the Salt Strand. Strike where the plates meet. If you cannot find where they meet, it will show you."
         "Three, and you walked back. That is the whole of the examination. The rest of the class is late.")
        (down-the-gullet iron-oath thessaly 3 visit (gullet . 1) 1 12 140 "A Look Down the Gullet"
         "We lost a squad at The Gullet, by The Ribs, east of Cinderfell. Go down as far as the Wet Stair and shout the roll. Do not go after anyone who answers."
         "All six answered? There were five. Well. I shall strike five names and leave a line under them.")
        (the-second-muster iron-oath harl 3 slay skeleton 4 13 150 "The Second Muster"
         "The old company is up and marching, and it is still wearing our mark. Relieve four of them. You will know them, for they keep step."
         "They held for eleven years after they were told to stand down. I should like to see any of you manage that.")

        (caps-for-the-lens glass-college quill 1 bring ash-cap 2 6 45 "Caps for the Lens"
         "Two ash-caps. We grind them, we smoke the great lens with them, and then we can look at the sun and find out what it wants."
         "Lovely. It does not seem to want anything. That is one page, and I had left room for ten.")
        (an-overdue-book glass-college lark 1 deliver cinderfell 1 5 50 "An Overdue Book"
         "This is eleven years overdue at the hall in Cinderfell. Hand it in, say that you found it, and do not mention me or the teeth marks."
         "Found it, did you? The fine is four hundred marks. I shall write it against Lark, who I see has been practicing a bite.")
        (room-temperature glass-college pim 1 visit (skarn-kiln . 1) 1 5 60 "Room Temperature"
         "I have a theory that Skarn Kiln is cold on purpose. Go in, stand in the Cold Flues, and form an opinion. I cannot go myself, because I have formed mine."
         "Cold on purpose. I knew it. Nobody will publish it, but I knew it.")
        (controlled-burning glass-college aldous 2 bring bog-lantern 3 10 80 "Controlled Burning"
         "Three bog-lanterns, for a fire that gives light and no heat. The last one gave heat and no light, and we did not find the edges of it for some time."
         "There. You may put your hand in it. Not that hand. I have only tried it with the left.")
        (peer-review glass-college ysolde 2 slay ocular-sentinel 2 10 140 "Peer Review"
         "Two ocular sentinels have been reading over our shoulders from as far away as the Burn. Close them. I will not be corrected by something with no hands."
         "Good. We were wrong on page nine, as it happens, but it was not their place to stare at it.")
        (field-work glass-college aldous 3 visit (drowned-lamps . 1) 1 12 130 "Field Work"
         "The Drowned Lamps, past Nobody's Gate, burn under water. I have written a book on why they cannot. Go in as far as the Settling Tanks and see whether they have read it."
         "Still lit. Then the book is wrong, or the water is. I shall write to the water.")
        (a-failed-experiment glass-college ysolde 3 slay lantern-maw 2 13 160 "A Failed Experiment"
         "Two lantern-maws in Loper's Mire answer to names. We gave them those names. I would rather that you did not learn them. Put an end to it."
         "Did they speak? No? That is better. That is a much better result than the last one.")

        (first-finger quiet-hands nobody-much 1 steal #t 1 6 40 "First Finger"
         "Everyone starts with one. Take a thing that belongs to somebody, with nobody seeing or hearing. Kneel if you must. Pride is loud."
         "There, and the sky stayed up. What did you take? No, do not tell me. I would only want it.")
        (the-wrong-parcel quiet-hands button 1 deliver cinderfell 1 5 50 "The Wrong Parcel"
         "I was given the wrong parcel, and it ticks. Take it to the house in Cinderfell. Walk quickly, but do not look as if you are walking quickly."
         "It is a clock. It is only a clock. Sit down, we all had to be told. Whose is it? Well, now it is ours.")
        (an-honest-purchase quiet-hands figs 1 bring mending 1 5 45 "An Honest Purchase"
         "We need a mending potion with a receipt. A guard asked whether we ever buy anything, and there was a silence. Go and buy one, in daylight, with your own marks."
         "Look at that. Paid for. I am going to have it framed.")
        (three-small-absences quiet-hands slip 2 steal #t 3 10 100 "Three Small Absences"
         "Three things gone, and nobody the wiser. Small ones. People will look a week for a spoon before they think of us, and by then they feel guilty about the spoon."
         "Three. I have had word from two of the houses already. One is blaming the cat. We will send the cat something.")
        (casing-the-crag quiet-hands may 2 visit (anvil-delve . 1) 1 10 110 "Casing the Crag"
         "The miners left Anvil Delve in a hurry, and people in a hurry leave things. It is under Anvil Crag, southwest of town. Walk the Upper Workings, touch nothing, and tell me what there is to touch."
         "Picks, boots, and a supper still laid out. Then they did not walk away, they ran. We do not rob that sort of place. We have a rule, and I have just made it.")
        (everyones-empty-chair quiet-hands slip 3 visit (tollhouse . 1) 1 12 140 "Everyone's Empty Chair"
         "There is a chair for us at Nobody's Tollhouse, at the Long Table. There always has been, and nobody has ever sat in it. Go in, see that it is empty, and do not sit down."
         "Empty, but pulled out. It was pushed in last year. I think that I shall send Dregs next time.")
        (the-quiet-week quiet-hands may 3 steal #t 5 13 170 "The Quiet Week"
         "Five in a row, and not one of them noticed. It is a thing we do before we trust a person with a key. The last one managed four and a half. We do not talk about the half."
         "Five. I had somebody watching you, and they noticed nothing, and I noticed that. You will do.")

        (sample-case salt-company tally 1 bring ember-heather 3 5 45 "Sample Case"
         "We are to sell heather to Brinehook, where they have only salt. Three sprigs for the sample case. Choose pretty ones. The ones we ship will not be."
         "Very nice. I almost want to pay you what they are worth. There, it has passed.")
        (weights-and-measures salt-company oakum 1 deliver cinderfell 1 6 55 "Weights and Measures"
         "This is the true pound. The Counting House in Cinderfell has asked to see it, because theirs has been losing weight. Do not carry it in your purse, or you will feel rich."
         "Ah. Ours is a tenth light. How dreadful. For eleven years, you say? We must on no account correct it in a rush.")
        (shrinkage salt-company hod 1 slay rat 3 5 40 "Shrinkage"
         "The books call it shrinkage. It is rats. Three of them, and then we can go back to calling it something else."
         "Three. I will enter them as staff who have left us.")
        (road-costs salt-company brisk 2 slay chitin-stalker 2 10 110 "Road Costs"
         "I have two lines in the accounts for the road north of Brinehook. One is for guards and the other is for wreaths. Kill two chitin-stalkers, and I can close the second."
         "Then the wreaths are surplus. Would you like one? You may have it at cost.")
        (a-firm-offer salt-company ottoline 2 deliver brinehook 1 10 90 "A Firm Offer"
         "Take this offer to our house in Brinehook. It is firm, it is final, and there is another underneath it in case they laugh."
         "They want us to buy our own warehouse? From ourselves? At that price I would be a fool to let me refuse.")
        (bulk-order salt-company penny 3 bring mending 3 12 160 "Bulk Order"
         "Three mending potions. I have a buyer who is about to need them and does not know it yet. Buy them singly, in different moods, so the price stays down."
         "Three, and no two from the same week. You have a gift. I will tell the buyer to go ahead and climb the ladder.")
        (prospecting salt-company ottoline 3 visit (anvil-delve . 2) 1 13 170 "Prospecting"
         "Somebody is selling shares in Anvil Delve, and it may be us. It lies southwest of town, at the foot of Anvil Crag. Go down to the Dropped Seam and see whether there is anything there to own."
         "Something in it beats? We cannot sell a mine with a pulse. We could sell it as livestock. Leave it with me.")

        (an-early-night last-courtesy gentle 1 kill townsfolk-1874 1 6 120 "An Early Night"
         "Bailiff Crake is camped in the open, east of the town wall and south of the road. He put nine families out in the snow, and one of them has saved up. Call on him. The law will not call it business, so let nobody see."
         "Asleep, then. Nine families will send nine very small bunches of flowers. We always pass them on.")
        (soft-soles last-courtesy crumb 1 bring grave-moss 2 5 40 "Soft Soles"
         "Two handfuls of grave-moss for the insides of your boots. A guest should never hear us coming. It is the only manners we insist on."
         "Walk to the door and back. Have you gone yet? Oh. Oh, that is very good.")
        (the-black-envelope last-courtesy tidy 1 deliver cinderfell 1 5 60 "The Black Envelope"
         "For the house in Cinderfell. It has a name in it. It is not yours. I looked, so that you would not have to wonder the whole way there."
         "Thank you. Hm. No, it is quite all right, it is only somebody I had hoped to outlive by more.")
        (among-the-stones last-courtesy solace 2 kill townsfolk-1875 1 10 180 "Quiet Among the Stones"
         "Deacon Sallow stands among the stones south of Hushwick, and he sells people the date of their own death. He has been right every time, for he arranges it. We cannot have amateurs."
         "Did he know the date? He did? And he stayed where he was. That is the first honest reading he ever gave.")
        (the-returned-guest last-courtesy lint 2 visit (vel-aruun . 1) 1 10 110 "The Returned Guest"
         "A gentleman we saw off last spring has been seen walking in Vel Aruun, in the Sunken Ossuary. Go and look. If he is up, it was not us who did it wrong. I only want to know."
         "Up, and cheerful? Then he has not complained. I will mark the file as closed, with a draft.")
        (low-tide last-courtesy amiable 3 kill townsfolk-1876 1 12 240 "Low Tide"
         "Salvor Gant is on the sand north of Brinehook. He hangs a false light on the bones there, and he lives on what the sea brings him. Eleven ships. Their owners have taken up a collection. See him out before the next one."
         "There were four ships off the Strand last night, and all four went by. They will never know to thank you. That is what the fee is for.")
        (a-song-cut-short last-courtesy solace 3 slay pale-choirist 2 13 170 "A Song Cut Short"
         "Two pale choiristers in the Grey Acres have begun to sing the names of our clients. It is a matter of confidence. Stop them in the middle of a verse, if you can."
         "Which verse? The third? Good, good. We are all in the fourth.")))))
