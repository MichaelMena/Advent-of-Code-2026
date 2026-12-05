-- Day 2

def inputData : String := "bvboobvrobrovvvyvrorovrobrooyvvyboorbybbyrrorvoorobboryorbyrvvvbovvboovvrobrovooyrvbvboorrvvyybvvrobyroyrrvvvorobororrrobvyovobyryrroovvorobooyororoyoooryrbvobroyyoovorrbroryryoyvbvoryvvovvoovoryooorbvorryoovvvovoooyoyrvoyybvoboooorrrbrborrrrroyoooryvorryyvrvrovvvorovorvorrrrroyroyobvvvobryyovyyrrbyrbyorrrooyryyoovobbrrooovorovvbbbrrboovybvyoyrrorobobvrbvoorroyoorrvrrrvrvrooroorvvrobvvoobvvoovyvyyorrobvrovyroovovovrorvvorbvovbrovvrorovoryvvoorvovrrovbvbbyvbrborrrborbvrbrorvovrrbrvrvrvoorbbvrobvobvoroorrooorbrovoobooybobvvbyyrvovvrvrvoovoroobrrrryovrooyrvvrryrvrrrovovoborvyvbooooooryroybryrovvyobrboboorvryyvbobvrrrooroovbybbvorobboooryobvorovroorrvroyobvvoovobooooroyoyovrboobovrvybyrroryoryyyooovvyoovrrroyovvobvobvrvbvbbvbvvroyboororooyrvvorrvyybyrorovyrvooorrovbovybboovrboovvvrvborrorvvrorobvrboybovvoobvvoovyryryyyorvrvovvbrvovbvybbvvvbrvvovvvorbbrorrryvrbooyybyoovrvbyvboovorvbborvoobvoovrrvrvrrbrvbbovryrbvvooovroorovroyborbrrorvyvrrbbrbvvrrvyobryovrbyvrrrooo" --Will update with input.txt on my laptop

#eval inputData.toList

def charToInt (c : Char): Int :=
   match c with
  | 'r' => 0
  | 'o' => 1
  | 'y' => 2
  | 'g' => 3
  | 'b' => 4
  | 'v' => 5
  | _ => panic! s!"panic!"

#eval charToInt 'v'

def countDistance (current  : Int) (next: Int): Int :=
  if current < next then next - current else 6 - current + next

#eval inputData.toList.map charToInt

def sumDistance (list: List Int) (position: Int): Int :=
  match list with
  | [] => 0
  | a :: rest => countDistance position a + sumDistance rest a

#eval sumDistance (inputData.toList.map charToInt) 0

def sortList (s : List Int): List Int :=
 s.mergeSort (· ≥ ·)

 #eval sortList (inputData.toList.map charToInt)

 #eval sumDistance (sortList (inputData.toList.map charToInt)) 0

#eval sumDistance [0, 2, 4, 0, 2, 4] 0
#eval sumDistance [0, 0, 4, 4, 2, 2] 0

#eval sumDistance [3, 0, 1, 1, 5, 2, 2, 1, 2, 1] 0
#eval sumDistance [0, 5, 3, 2, 2, 2, 1, 1, 1, 1] 0


#eval sumDistance [0, 5] 0



#eval countDistance 0 0
#eval countDistance 0 5

#eval countDistance 1 1
#eval countDistance 1 0
#eval countDistance 1 5

def lt_zero_then_desc (a b : Int) : Bool :=
  match a, b with
  | 0, 0 => false
  | 0, _ => true
  | _, 0 => false
  | _, _ => b < a

#eval (inputData.toList.map charToInt).mergeSort lt_zero_then_desc

#eval sumDistance ((inputData.toList.map charToInt).mergeSort lt_zero_then_desc) 0
