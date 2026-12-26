(*----------------------------------------------------------------------------*
 # 3. domača naloga
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 V tej domači nalogi bomo spoznali dva splošna pristopa k reševanju
 problemov.

 Pri pristopu _deli in vladaj_ problem razdelimo na manjše podprobleme iste
 vrste, jih rešimo rekurzivno, nato pa iz njihovih rešitev sestavimo rešitev
 celotnega problema. Tako deluje urejanje z zlivanjem: seznam razpolovimo,
 vsako polovico uredimo posebej, nato pa urejeni polovici zlijemo. Ker so
 podproblemi dovolj manjši od prvotnega problema, je rekurzija plitva in
 postopek hiter.

 Pri _dinamičnem programiranju_ se podproblemi prekrivajo, saj do istega
 podproblema pridemo po več različnih poteh. Naivna rekurzija bi ga zato
 reševala znova in znova, kar lahko traja eksponentno dolgo. Rešitve
 podproblemov si zato zapomnimo, bodisi z memoizacijo bodisi tako, da tabelo
 rešitev izpolnjujemo od manjših podproblemov proti večjim.

 Pri nalogah, ki zahtevajo določeno časovno zahtevnost, so nekateri testi
 dovolj veliki, da jih počasnejša rešitev ne bo opravila v razumnem času.
 Vsak primer ima zato časovno omejitev (približno 5 sekund), po kateri je
 izračun prekinjen in primer označen s `(prekoračena časovna omejitev)`.
 Omejitev je v spremenljivki `casovna_omejitev` med pripomočki za
 testiranje na koncu datoteke. Za delovanje potrebujete OCaml 5.0 ali novejši.
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 ## Deli in vladaj
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 ### Urejanje z zlivanjem
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `razpolovi : 'a list -> 'a list * 'a list`, ki seznam
 dolžine `n` razdeli na začetni del z `n / 2` elementi (zaokroženo navzdol) in
 preostanek. Vrstni red elementov naj se ohrani.

 # razpolovi [1; 2; 3; 4; 5];;
 - : int list * int list = ([1; 2], [3; 4; 5])
[*----------------------------------------------------------------------------*)

let razpolovi sez =
  let n = List.length sez / 2 in
  let rec pomozna sez n =
    match sez with
    | [] -> ([], [])
    | x :: xs ->
        if n = 0 then ([], sez)
        else
          let (levi, desni) = pomozna xs (n - 1) in
          (x :: levi, desni)
  in
  pomozna sez n

(*----------------------------------------------------------------------------*
 Funkciji `zlij` in `uredi_z_zlivanjem` smo napisali že na predavanjih. Tu
 sta zapisani znova, le da seznam razdelimo s funkcijo `razpolovi`, zato oba
 dela ostaneta strnjena. To bomo potrebovali pri štetju podseznamov z vsoto v
 danem intervalu.
[*----------------------------------------------------------------------------*)

let rec zlij xs ys =
  match (xs, ys) with
  | [], zs | zs, [] -> zs
  | x :: xs', y :: ys' -> if x <= y then x :: zlij xs' ys else y :: zlij xs ys'

let rec uredi_z_zlivanjem = function
  | ([] | [ _ ]) as xs -> xs
  | xs ->
      let levo, desno = razpolovi xs in
      zlij (uredi_z_zlivanjem levo) (uredi_z_zlivanjem desno)

(*----------------------------------------------------------------------------*
 ### Štetje inverzij

 Inverzija v seznamu je par elementov, pri katerem je večji element pred
 manjšim. Seznam `[3; 1; 4; 2]` ima tako tri inverzije: `(3, 1)`, `(3, 2)` in
 `(4, 2)`. Število inverzij pove, kako daleč je seznam od urejenega. Je na
 primer enako številu menjav sosednjih elementov, ki jih naredi urejanje z
 mehurčki. Če pregledamo vse pare, inverzije preštejemo v času O(n²), s
 pristopom deli in vladaj pa jih lahko v času O(n log n).

 Število inverzij seznama je vsota števila inverzij v njegovi levi polovici,
 števila inverzij v njegovi desni polovici in števila parov, pri katerih je
 večji element v levi, manjši pa v desni polovici. Ker se število parov
 slednje vrste z urejanjem posamezne polovice ne spremeni, jih lahko
 preštejemo kar med zlivanjem urejenih polovic.
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `zlij_in_prestej : 'a list -> 'a list -> 'a list * int`,
 ki zlije dva naraščajoče urejena seznama in hkrati prešteje, koliko je parov
 `(x, y)`, kjer je `x` iz prvega, `y` pa iz drugega seznama, in velja `x > y`.
 Funkcija naj porabi O(n) časa, kjer je n skupna dolžina seznamov.

 Namig: ko na začetek zlitja postavimo element iz drugega seznama, je ta
 manjši od vseh elementov, ki so ostali v prvem seznamu.

 # zlij_in_prestej [1; 4; 5] [2; 3; 6];;
 - : int list * int = ([1; 2; 3; 4; 5; 6], 4)
[*----------------------------------------------------------------------------*)

let zlij_in_prestej sez1 sez2 = 
  let rec pomozna sez1 sez2 dolzina =
    match (sez1, sez2) with
    | [], xs -> (xs, 0)
    | xs, [] -> (xs, 0)
    | x :: xs, y :: ys ->
        if x <= y then
          let (zlit, st) = pomozna xs sez2 (dolzina - 1) in
          (x :: zlit, st)
        else
          let (zlit, st) = pomozna sez1 ys dolzina in
          (y :: zlit, st + dolzina)
  in
  pomozna sez1 sez2 (List.length sez1)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `stevilo_inverzij : 'a list -> int`, ki v času
 O(n log n) prešteje inverzije v seznamu.

 # stevilo_inverzij [3; 1; 4; 2];;
 - : int = 3
[*----------------------------------------------------------------------------*)

let stevilo_inverzij sez =
  let rec pomozna sez =
    match sez with
    | [] | [_] -> (sez, 0)
    | _ ->
        let levo, desno = razpolovi sez in
        let (l, st1) = pomozna levo in
        let (d, st2) = pomozna desno in
        let (zlit, st3) = zlij_in_prestej l d in
        (zlit, st1 + st2 + st3)
  in
  let (_, st) = pomozna sez in
  st

(*----------------------------------------------------------------------------*
 ### Podseznami z vsoto v danem intervalu

 Dan je seznam dnevnih sprememb temperature. Zanima nas, koliko je obdobij
 (strnjenih nepraznih podseznamov), v katerih se je temperatura skupno
 spremenila za vsaj `a` in največ `b` stopinj. Seznam dolžine n ima
 n (n + 1) / 2 strnjenih nepraznih podseznamov, zato jih s pregledom vseh
 preštejemo v času O(n²). S pristopom deli in vladaj gre hitreje.

 Za seznam x₁, x₂, …, xₙ naj bodo s₀ = 0 in sₖ = x₁ + ⋯ + xₖ njegove delne
 vsote. Vsota podseznama od (i + 1)-tega do j-tega elementa je tedaj
 sⱼ - sᵢ, zato iščemo pare indeksov i < j, za katere velja
 a ≤ sⱼ - sᵢ ≤ b. Podobno kot pri inverzijah seznam delnih vsot
 razpolovimo. Iskani pari so bodisi v celoti v levi polovici, bodisi v
 celoti v desni polovici, bodisi je sᵢ v levi, sⱼ pa v desni polovici.
 Število parov zadnje vrste se z urejanjem posamezne polovice ne spremeni,
 zato jih lahko preštejemo kar v urejenih polovicah.
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `delne_vsote : int list -> int list`, ki vrne seznam
 delnih vsot s₀, s₁, …, sₙ. Funkcija naj porabi O(n) časa.

 # delne_vsote [3; -1; 2];;
 - : int list = [0; 3; 2; 4]
[*----------------------------------------------------------------------------*)

let delne_vsote sez =
  let rec pomozna vsota sez =
    match sez with
    | [] -> []
    | x :: xs ->
        let nova_vsota = vsota + x in
        nova_vsota :: pomozna nova_vsota xs
  in
  0 :: pomozna 0 sez

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `stevilo_parov_do : int -> int list -> int list -> int`,
 ki za število `c` ter naraščajoče urejena seznama `xs` in `ys` prešteje,
 koliko je parov `(x, y)`, kjer je `x` iz seznama `xs`, `y` pa iz seznama
 `ys`, in velja `y - x ≤ c`. Funkcija naj porabi O(m + n) časa, kjer sta m
 in n dolžini seznamov.

 Namig: seznam `ys` pregledujte od najmanjšega elementa proti največjemu.
 Element `x`, za katerega je `y - x > c`, ne tvori ustreznega para niti z
 nobenim od nadaljnjih, večjih elementov seznama `ys`.

 # stevilo_parov_do 1 [1; 2; 4] [2; 3; 5];;
 - : int = 6
[*----------------------------------------------------------------------------*)

let stevilo_parov_do c sez1 sez2 =
  let rec pomozna xs ys n =
    match xs, ys with
    | [], _ -> 0
    | x :: xs', _ ->
        let rec prestej ys n =
          match ys with
          | y :: ys' when y <= x + c ->
              prestej ys' (n + 1)
          | _ -> (ys, n)
        in
        let (ys, n) = prestej ys n in
        n + pomozna xs' ys n
  in
  pomozna sez1 sez2 0

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `stevilo_podseznamov_z_vsoto : int -> int -> int list -> int`,
 ki za cela števila `a ≤ b` v času O(n log n) prešteje strnjene neprazne
 podsezname, katerih vsota je vsaj `a` in največ `b`.

 Namig: število parov z razliko med `a` in `b` je enako številu parov z
 razliko največ `b`, zmanjšanemu za število parov z razliko največ `a - 1`.

 # stevilo_podseznamov_z_vsoto 1 3 [2; -1; 3; -4];;
 - : int = 4
[*----------------------------------------------------------------------------*)

let stevilo_podseznamov_z_vsoto a b sez =
  let vsote = delne_vsote sez in

  let rec pomozna sez =
    match sez with
    | [] | [_] -> (sez, 0)
    | _ ->
        let levo, desno = razpolovi sez in

        let (l, st1) = pomozna levo in
        let (d, st2) = pomozna desno in

        let st3 =
          stevilo_parov_do b l d -
          stevilo_parov_do (a - 1) l d
        in

        (zlij l d, st1 + st2 + st3)
  in

  snd (pomozna vsote)

(*----------------------------------------------------------------------------*
 ### Množenje polinomov

 Polinome s celimi koeficienti tako kot na predavanjih o modularnosti
 predstavimo s seznami koeficientov, začenši s prostim členom. Polinom
 3 - x + 2x³ tako predstavimo s seznamom `[3; -1; 0; 2]`. Da je zapis
 enoličen, zadnji element seznama ne sme biti 0, zato ničelni polinom
 predstavimo s praznim seznamom. Predpostavite lahko, da so vsi polinomi, ki
 jih funkcije dobijo, zapisani na tak način, in poskrbite, da bodo tudi vsi
 polinomi, ki jih vrnejo, zapisani tako.

 Funkcije `pocisti`, `sestej` in `pomnozi_naivno` (na predavanjih `zmnozi`)
 smo napisali že na predavanjih, zato so spodaj skupaj s pomožnima funkcijama
 `odstej` in `pomnozi_z_x_na` že napisane. Funkcija `pomnozi_z_x_na k p`
 polinom `p` pomnoži z xᵏ, funkcija `pomnozi_naivno` pa polinoma zmnoži v
 času O(mn), kjer sta m in n dolžini seznamov.
[*----------------------------------------------------------------------------*)

type polinom = int list

let pocisti koeficienti =
  let rec odstrani_nicle = function 0 :: ks -> odstrani_nicle ks | ks -> ks in
  List.rev (odstrani_nicle (List.rev koeficienti))

let sestej p q =
  let rec sestej' p q =
    match (p, q) with
    | [], r | r, [] -> r
    | a :: p', b :: q' -> (a + b) :: sestej' p' q'
  in
  pocisti (sestej' p q)

let odstej p q = sestej p (List.map (fun b -> -b) q)
let pomnozi_z_x_na k p = if p = [] then [] else List.init k (fun _ -> 0) @ p

let rec pomnozi_naivno p q =
  match p with
  | [] -> []
  | a :: p' ->
      sestej (List.map (fun b -> a * b) q) (pomnozi_z_x_na 1 (pomnozi_naivno p' q))

(*----------------------------------------------------------------------------*
 Hitreje lahko polinoma zmnožimo s Karacubovim algoritmom. Polinoma p in q
 zapišemo kot p = p₀ + xᵏ p₁ in q = q₀ + xᵏ q₁, kjer je k polovica dolžine
 daljšega od seznamov (zaokrožena navzdol), polinoma p₀ in q₀ pa imata največ
 k koeficientov. Tedaj je

   p q = p₀ q₀ + xᵏ (p₀ q₁ + p₁ q₀) + x²ᵏ p₁ q₁.

 Namesto štirih produktov polovičnih polinomov izračunamo le tri:

   z₀ = p₀ q₀,  z₂ = p₁ q₁  in  z₁ = (p₀ + p₁)(q₀ + q₁) - z₀ - z₂,

 saj je z₁ = p₀ q₁ + p₁ q₀. Z njimi je p q = z₀ + xᵏ z₁ + x²ᵏ z₂. Ker
 problem velikosti n prevedemo na tri probleme velikosti n / 2, algoritem
 porabi O(n^(log₂ 3)) ≈ O(n^1.585) časa.
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `razcepi : int -> polinom -> polinom * polinom`, ki
 polinom p zapiše kot p = p₀ + xᵏ p₁, kjer ima p₀ največ k koeficientov,
 in vrne par `(p₀, p₁)`.

 # razcepi 2 [3; 0; 0; 2; 1];;
 - : int list * int list = ([3], [0; 2; 1])
[*----------------------------------------------------------------------------*)

let razcepi k p =
  let rec pomozna k p =
    match p with
    | [] -> ([], [])
    | _ when k <= 0 -> ([], p)
    | x :: xs ->
        let (p0, p1) = pomozna (k - 1) xs in
        (x :: p0, p1)
  in
  let (p0, p1) = pomozna k p in
  (pocisti p0, pocisti p1)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `karacuba : polinom -> polinom -> polinom`, ki polinoma
 zmnoži s Karacubovim algoritmom. Kadar ima kateri od polinomov manj kot dva
 koeficienta (ali, če želite, kadar sta oba polinoma dovolj kratka), naj
 uporabi naivno množenje.

 # karacuba [1; 2; 3] [4; 5; 6];;
 - : int list = [4; 13; 28; 27; 18]
[*----------------------------------------------------------------------------*)

let rec karacuba p q =
  match (p, q) with
  | [], _ | _, [] -> []
  | [_], _ | _, [_] -> pomnozi_naivno p q
  | _ ->
      let k = max (List.length p) (List.length q) / 2 in

      let (p0, p1) = razcepi k p in
      let (q0, q1) = razcepi k q in

      let z0 = karacuba p0 q0 in
      let z2 = karacuba p1 q1 in

      let z1 =
        odstej
          (odstej
             (karacuba (sestej p0 p1) (sestej q0 q1))
             z0)
          z2
      in

      pocisti
        (sestej
           (sestej z0 (pomnozi_z_x_na k z1))
           (pomnozi_z_x_na (2 * k) z2))

(*----------------------------------------------------------------------------*
 ### Večinski element

 Element seznama dolžine n je _večinski_, če se v seznamu pojavi več kot
 n / 2-krat. Seznam ima torej največ en večinski element. Če seznam
 razpolovimo, je večinski element celotnega seznama večinski tudi v vsaj eni
 od polovic: če bi se v vsaki polovici pojavil največ v polovici primerov, bi
 se tudi v celotnem seznamu. Zato je dovolj, da kandidata iz obeh polovic
 preverimo na celotnem seznamu.
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `stevilo_pojavitev : 'a -> 'a list -> int`, ki vrne,
 kolikokrat se dani element pojavi v seznamu.

 # stevilo_pojavitev 2 [1; 2; 3; 2];;
 - : int = 2
[*----------------------------------------------------------------------------*)

let stevilo_pojavitev x sez =
  let rec stetje acc x =
    function
    | [] -> acc
    | y :: ys -> 
      if y = x then stetje (acc + 1) x ys
      else stetje acc x ys
  in
  stetje 0 x sez

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `vecinski_element : 'a list -> 'a option`, ki s pristopom
 deli in vladaj v času O(n log n) vrne večinski element seznama, če ta
 obstaja.

 # vecinski_element [3; 1; 3; 2; 3];;
 - : int option = Some 3
 # vecinski_element [3; 1; 3; 2];;
 - : int option = None
[*----------------------------------------------------------------------------*)

let rec vecinski_element sez =
  match sez with
  | [] -> None
  | [x] -> Some x
  | _ ->
      let (l, d) = razpolovi sez in
      let x = vecinski_element l in
      let y = vecinski_element d in

      let vecinski = function
        | None -> false
        | Some a -> stevilo_pojavitev a sez > List.length sez / 2
      in

      if vecinski x then x
      else if vecinski y then y
      else None

(*----------------------------------------------------------------------------*
 ## Dinamično programiranje
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 ### Memoizacija

 Na predavanjih smo spoznali funkcijo `dodaj_spomin`, ki sprejme _odvito_
 rekurzivno funkcijo, torej funkcijo, ki namesto rekurzivnega klica pokliče
 funkcijo, ki jo dobi kot prvi argument. Funkcija `dodaj_spomin` vrne
 funkcijo, ki si izračunane vrednosti zapomni v zgoščevalni tabeli, zato
 vsako vrednost izračuna le enkrat. Na predavanjih smo z njo pohitrili
 štetje stolpov iz kock. Na primer, Fibonaccijeva števila z njo izračunamo
 kot:

   let fib =
     let odviti_fib fib n = if n < 2 then n else fib (n - 1) + fib (n - 2) in
     dodaj_spomin odviti_fib

 Funkcijo `dodaj_spomin` lahko uporabljate v vseh nalogah tega razdelka.
 Kadar ima funkcija več argumentov, jih zložite v par ali trojico. Kot vedno
 pa lahko podprobleme rešujete tudi brez nje, na primer s tabelo.
[*----------------------------------------------------------------------------*)

let dodaj_spomin odviti_f =
  let spomin = Hashtbl.create 512 in
  let rec f x =
    match Hashtbl.find_opt spomin x with
    | Some y -> y
    | None ->
        let y = odviti_f f x in
        Hashtbl.add spomin x y;
        y
  in
  f

(*----------------------------------------------------------------------------*
 Po stopnicah se vzpenjamo s koraki, katerih dolžine so podane v seznamu
 različnih pozitivnih števil. Sestavite funkcijo
 `stevilo_nacinov : int list -> int -> int`, ki vrne, na koliko načinov se
 lahko povzpnemo natanko `n` stopnic visoko. Načina sta različna, če se
 razlikujeta v zaporedju korakov. Na 0 stopnic se lahko povzpnemo na en
 način, in sicer tako, da ne naredimo nobenega koraka.

 # stevilo_nacinov [1; 2] 4;;
 - : int = 5
[*----------------------------------------------------------------------------*)

let stevilo_nacinov sez n =
  let odviti f n =
    if n = 0 then 1
    else if n < 0 then 0
    else
      List.fold_left
        (fun vsota k ->
          if k <= n then vsota + f (n - k)
          else vsota)
        0 sez
  in
  let f = dodaj_spomin odviti in
  f n

(*----------------------------------------------------------------------------*
 ### Kovanci

 Na voljo imamo neomejeno število kovancev z vrednostmi, ki so podane v
 seznamu različnih pozitivnih števil. Vrstni red kovancev v seznamu ni
 pomemben. Zneske, ki jih plačujemo, bodo nenegativna cela števila.
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `stevilo_razclenitev : int list -> int -> int`, ki vrne,
 na koliko načinov lahko s kovanci plačamo natanko dani znesek. Tokrat
 vrstni red kovancev ni pomemben, zato sta plačili 2 + 2 + 1 in 1 + 2 + 2
 enaki. Znesek 0 lahko plačamo na en način.

 Namig: plačila, pri katerih uporabimo prvi kovanec s seznama, ločite od
 plačil, pri katerih ga ne uporabimo.

 # stevilo_razclenitev [1; 2; 5] 5;;
 - : int = 4
[*----------------------------------------------------------------------------*)

let stevilo_razclenitev sez n =
  let odviti f (kovanci, n) =
    if n = 0 then 1
    else if n < 0 then 0
    else
      match kovanci with
      | [] -> 0
      | x :: xs ->
          f (kovanci, n - x) + f (xs, n)
  in
  let f = dodaj_spomin odviti in
  f (sez, n)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `najmanj_kovancev : int list -> int -> int option`, ki
 vrne najmanjše število kovancev, s katerimi lahko plačamo natanko dani
 znesek, oziroma `None`, če zneska ne moremo plačati. Pozor: požrešni
 postopek, ki vedno vzame največji kovanec, ki še gre, ne deluje vedno.

 # najmanj_kovancev [1; 3; 4] 6;;
 - : int option = Some 2
 # najmanj_kovancev [2] 3;;
 - : int option = None
[*----------------------------------------------------------------------------*)

let najmanj_kovancev sez n =
  let odviti f n =
    if n = 0 then Some 0
    else if n < 0 then None
    else
      List.fold_left
        (fun najboljse k ->
          match f (n - k) with
          | None -> najboljse
          | Some st ->
              let novo = st + 1 in
              match najboljse with
              | None -> Some novo
              | Some staro -> Some (min staro novo))
        None sez
  in
  let f = dodaj_spomin odviti in
  f n

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `kovanci_za : int list -> int -> int list option`, ki
 vrne seznam kovancev, s katerimi plačamo dani znesek z najmanjšim številom
 kovancev, oziroma `None`, če zneska ne moremo plačati. Če je najboljših
 plačil več, lahko vrnete katerokoli, kovanci pa so lahko v poljubnem
 vrstnem redu.

 # kovanci_za [1; 3; 4] 6;;
 - : int list option = Some [3; 3]
[*----------------------------------------------------------------------------*)

let kovanci_za sez n =
  let odviti f n =
    if n = 0 then Some []
    else if n < 0 then None
    else
      List.fold_left
        (fun najboljse k ->
          match f (n - k) with
          | None -> najboljse
          | Some seznam ->
              let novo = k :: seznam in
              match najboljse with
              | None -> Some novo
              | Some staro ->
                  if List.length novo < List.length staro
                  then Some novo
                  else najboljse)
        None sez
  in
  let f = dodaj_spomin odviti in
  f n

(*----------------------------------------------------------------------------*
 ### Najdaljše skupno podzaporedje

 Podzaporedje niza dobimo tako, da iz niza izbrišemo nekaj (lahko tudi nič)
 znakov, preostale pa pustimo v enakem vrstnem redu. Niz "rak" je tako
 podzaporedje niza "korak", niz "kar" pa ne. Najdaljše skupno podzaporedje
 (NSP) dveh nizov je najdaljši niz, ki je podzaporedje obeh. Niza "ABCBDAB"
 in "BDCABA" imata na primer najdaljše skupno podzaporedje dolžine 4, takih
 podzaporedij pa je več, na primer "BCBA", "BDAB" in "BCAB".

 Podproblemi so najdaljša skupna podzaporedja končnih delov nizov. Če se
 končna dela začneta z istim znakom, ga je vedno najbolje vzeti v skupno
 podzaporedje. Sicer prvega znaka vsaj enega od končnih delov ne vzamemo,
 zato preizkusimo obe možnosti. Pri vseh nalogah lahko predpostavite, da
 nizi vsebujejo le znake ASCII.
[*----------------------------------------------------------------------------*)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `dolzina_nsp : string -> string -> int`, ki vrne dolžino
 najdaljšega skupnega podzaporedja dveh nizov. Funkcija naj porabi O(mn)
 časa, kjer sta m in n dolžini nizov.

 # dolzina_nsp "ABCBDAB" "BDCABA";;
 - : int = 4
[*----------------------------------------------------------------------------*)

let dolzina_nsp niz1 niz2 =
  let m = String.length niz1 in
  let n = String.length niz2 in

  let odviti f (i, j) =
    if i = m || j = n then 0
    else if niz1.[i] = niz2.[j] then
      1 + f (i + 1, j + 1)
    else
      max (f (i + 1, j)) (f (i, j + 1))
  in

  let f = dodaj_spomin odviti in
  f (0, 0)

(*----------------------------------------------------------------------------*
 Sestavite funkcijo `nsp : string -> string -> string`, ki vrne najdaljše
 skupno podzaporedje dveh nizov. Če je takih podzaporedij več, lahko vrnete
 katerokoli.

 Namig: podproblemi naj poleg dolžine vrnejo še seznam znakov skupnega
 podzaporedja. Seznam na koncu pretvorite v niz, na primer s funkcijama
 `List.to_seq` in `String.of_seq`.

 # nsp "ABCBDAB" "BDCABA";;
 - : string = "BDAB"
[*----------------------------------------------------------------------------*)

let nsp niz1 niz2 =
  let m = String.length niz1 in
  let n = String.length niz2 in

  let odviti f (i, j) =
    if i = m || j = n then
      (0, [])
    else if niz1.[i] = niz2.[j] then
      let (dolzina, seznam) = f (i + 1, j + 1) in
      (dolzina + 1, niz1.[i] :: seznam)
    else
      let (d1, l1) = f (i + 1, j) in
      let (d2, l2) = f (i, j + 1) in
      if d1 >= d2 then (d1, l1)
      else (d2, l2)
  in

  let f = dodaj_spomin odviti in
  let (_, znaki) = f (0, 0) in
  String.of_seq (List.to_seq znaki)

(* Pripomočki za testiranje - ignorirajte *)

type ('a, 'b) test_case = {
  input : 'a;
  expected_output : ('b, exn) result;
  description : string;
}

type ('a, 'b) test_suite = {
  cases : ('a, 'b) test_case list;
  fn : 'a -> 'b;
  name : string;
}

let uncurry_f_2 f (x, y) = f x y
let uncurry_f_3 f (x, y, z) = f x y z
let uncurry_f_4 f (x, y, z, w) = f x y z w
let uncurry_f_5 f (x, y, z, w, v) = f x y z w v

(* Časovna omejitev za posamezen primer, merjena v sekundah procesorskega
   časa. Ker med testom en procesor porabi tudi nadzorna domena, to ustreza
   približno polovici toliko sekund dejanskega časa. *)
let casovna_omejitev = ref 10.

exception Prekoracena_casovna_omejitev

(* Izračuna [f x]. Če računanje traja predolgo, ga prekine z izjemo
   [Prekoracena_casovna_omejitev]. Nadzorna domena ob prekoračitvi sproži
   cikel čistilca pomnilnika, ob koncu katerega glavna domena izvede alarm, ki
   sproži izjemo. Tako prekinemo tudi računanje, ki ne zaseda pomnilnika. *)
let s_casovno_omejitvijo f x =
  let aktiven = Atomic.make true in
  let prekinjeno = Atomic.make false in
  let alarm =
    Gc.create_alarm (fun () ->
        if Atomic.get aktiven && Atomic.get prekinjeno then
          raise Prekoracena_casovna_omejitev)
  in
  let nadzornik =
    Domain.spawn (fun () ->
        let zacetek = Sys.time () in
        let zadnji_poskus = ref zacetek in
        while Atomic.get aktiven do
          let zdaj = Sys.time () in
          if zdaj -. zacetek > !casovna_omejitev && zdaj -. !zadnji_poskus > 0.1
          then (
            Atomic.set prekinjeno true;
            zadnji_poskus := zdaj;
            Gc.full_major ())
          else Domain.cpu_relax ()
        done)
  in
  Fun.protect
    ~finally:(fun () ->
      Atomic.set aktiven false;
      Domain.join nadzornik;
      Gc.delete_alarm alarm)
    (fun () -> f x)

let tester suite =
  List.fold_left
    (fun (correct, incorrect) { input; expected_output; description } ->
      try
        let actual_output = s_casovno_omejitvijo suite.fn input in
        match expected_output with
        | Ok expected_output when actual_output = expected_output ->
            (correct + 1, incorrect)
        | _ -> (correct, description :: incorrect)
      with
      | Prekoracena_casovna_omejitev ->
          ( correct,
            (description ^ " (prekoračena časovna omejitev)") :: incorrect )
      | e -> (
          match expected_output with
          | Error expected_exception when e = expected_exception ->
              (correct + 1, incorrect)
          | _ ->
              ( correct,
                (description ^ " (exception: " ^ Printexc.to_string e ^ ")")
                :: incorrect )))
    (0, []) suite.cases

let run_suite suite verbose =
  let correct, incorrect = tester suite in
  if verbose then (
    Printf.printf "Test suite: %s\n" suite.name;
    Printf.printf "Correct: %d\n" correct;
    Printf.printf "Incorrect: %d\n" (List.length incorrect);
    List.iter (Printf.printf "- %s\n") incorrect;
    Printf.printf "\n";
    Printf.printf "Test suite: %s - Correct: %d, Incorrect: %d, Total: %f\n"
      suite.name correct (List.length incorrect)
      (float_of_int correct /. float_of_int (correct + List.length incorrect));
    Printf.printf "\n")
  else
    Printf.printf "Test suite: %s - Correct: %d, Incorrect: %d, Total: %f\n"
      suite.name correct (List.length incorrect)
      (float_of_int correct /. float_of_int (correct + List.length incorrect));
  (correct, List.length incorrect)

(* Testiranje *)

(* Psevdonaključni seznami, ki so enaki ob vsakem zagonu. *)
let psevdo n m = List.init n (fun i -> ((i * 7919) + 13) mod m)
let spremembe n = List.init n (fun i -> (((i * 7919) + 13) mod 101) - 51)

(* Neodvisno (tabelarično) množenje polinomov za preverjanje rezultatov. *)
let zmnozi_tabelaricno p q =
  match (p, q) with
  | [], _ | _, [] -> []
  | _ ->
      let a = Array.of_list p and b = Array.of_list q in
      let c = Array.make (Array.length a + Array.length b - 1) 0 in
      Array.iteri
        (fun i x -> Array.iteri (fun j y -> c.(i + j) <- c.(i + j) + (x * y)) b)
        a;
      Array.to_list c

let polinom_a = List.init 1000 (fun i -> ((i * 37) mod 101) - 50) @ [ 1 ]
let polinom_b = List.init 777 (fun i -> ((i * 53) mod 89) - 44) @ [ -3 ]

(* Psevdonaključni nizi, ki so enaki ob vsakem zagonu. *)
let psevdo_niz n a =
  String.init n (fun i -> "acgt".[(i + a) * (i + 13) * 7919 mod 1009 mod 4])

(* Dolžina NSP, izračunana s tabelo. *)
let nsp_s_tabelo s t =
  let m = String.length s and n = String.length t in
  let d = Array.make_matrix (m + 1) (n + 1) 0 in
  for i = 1 to m do
    for j = 1 to n do
      d.(i).(j) <-
        (if s.[i - 1] = t.[j - 1] then d.(i - 1).(j - 1) + 1
         else max d.(i - 1).(j) d.(i).(j - 1))
    done
  done;
  d.(m).(n)

(* Ali je prvi niz podzaporedje drugega. *)
let je_podzaporedje s t =
  let rec preveri i j =
    i = String.length s
    || j < String.length t
       && if s.[i] = t.[j] then preveri (i + 1) (j + 1) else preveri i (j + 1)
  in
  preveri 0 0

let pari_nizov =
  [
    ("ABCBDAB", "BDCABA", "Primer iz navodil");
    ("", "", "Prazna niza");
    ("", "abc", "Prvi niz je prazen");
    ("abc", "", "Drugi niz je prazen");
    ("abc", "abc", "Enaka niza");
    ("abc", "def", "Brez skupnih znakov");
    ("rak", "korak", "Prvi niz je podzaporedje drugega");
    ("korak", "rak", "Drugi niz je podzaporedje prvega");
    ("kitten", "sitting", "Besedi kitten in sitting");
    ("programiranje", "programer", "Besedi programiranje in programer");
    ("ananas", "banana", "Besedi ananas in banana");
    (psevdo_niz 300 1, psevdo_niz 280 2, "Dolga niza");
  ]

(* Neodvisna preverjanja rešitev, ki niso enolične. *)
let preveri_kovance kovanci znesek = function
  | None -> None
  | Some placilo ->
      Some
        ( List.length placilo,
          List.fold_left ( + ) 0 placilo = znesek
          && List.for_all (fun k -> List.mem k kovanci) placilo )

let razpolovi_suite =
  {
    name = "razpolovi";
    fn = razpolovi;
    cases =
      [
        {
          input = [];
          expected_output = Ok ([], []);
          description = "Prazen seznam";
        };
        {
          input = [ 1 ];
          expected_output = Ok ([], [ 1 ]);
          description = "En element";
        };
        {
          input = [ 1; 2 ];
          expected_output = Ok ([ 1 ], [ 2 ]);
          description = "Dva elementa";
        };
        {
          input = [ 1; 2; 3; 4; 5 ];
          expected_output = Ok ([ 1; 2 ], [ 3; 4; 5 ]);
          description = "Liho mnogo elementov";
        };
        {
          input = [ 4; 3; 2; 1 ];
          expected_output = Ok ([ 4; 3 ], [ 2; 1 ]);
          description = "Sodo mnogo elementov";
        };
        {
          input = List.init 1001 (fun i -> i);
          expected_output =
            Ok (List.init 500 (fun i -> i), List.init 501 (fun i -> 500 + i));
          description = "Tisoč in en element";
        };
      ];
  }

let zlij_in_prestej_suite =
  {
    name = "zlij_in_prestej";
    fn = uncurry_f_2 zlij_in_prestej;
    cases =
      [
        {
          input = ([], []);
          expected_output = Ok ([], 0);
          description = "Dva prazna seznama";
        };
        {
          input = ([ 1; 4; 5 ], [ 2; 3; 6 ]);
          expected_output = Ok ([ 1; 2; 3; 4; 5; 6 ], 4);
          description = "Primer iz navodil";
        };
        {
          input = ([ 1; 2 ], [ 3; 4 ]);
          expected_output = Ok ([ 1; 2; 3; 4 ], 0);
          description = "Brez inverzij";
        };
        {
          input = ([ 3; 4 ], [ 1; 2 ]);
          expected_output = Ok ([ 1; 2; 3; 4 ], 4);
          description = "Vsi pari so inverzije";
        };
        {
          input = ([ 2; 2 ], [ 1; 2; 3 ]);
          expected_output = Ok ([ 1; 2; 2; 2; 3 ], 2);
          description = "Enaki elementi niso inverzije";
        };
        {
          input = ([ 5 ], [ 1; 2; 3; 4 ]);
          expected_output = Ok ([ 1; 2; 3; 4; 5 ], 4);
          description = "En element v prvem seznamu";
        };
        {
          input = ([ 1; 2; 3; 4 ], []);
          expected_output = Ok ([ 1; 2; 3; 4 ], 0);
          description = "Drugi seznam je prazen";
        };
        {
          input = ([], [ 1; 2; 3 ]);
          expected_output = Ok ([ 1; 2; 3 ], 0);
          description = "Prvi seznam je prazen";
        };
        {
          input = ([ 2; 2; 3 ], [ 2; 2 ]);
          expected_output = Ok ([ 2; 2; 2; 2; 3 ], 2);
          description = "Enaki elementi na začetku obeh seznamov";
        };
        {
          input = (List.init 500 (fun i -> (2 * i) + 1), List.init 500 (fun i -> 2 * i));
          expected_output = Ok (List.init 1000 (fun i -> i), 125250);
          description = "Liha in soda števila";
        };
        {
          input =
            ( List.init 100000 (fun i -> (2 * i) + 1),
              List.init 100000 (fun i -> 2 * i) );
          expected_output = Ok (List.init 200000 (fun i -> i), 5000050000);
          description = "Liha in soda števila do 200000";
        };
      ];
  }

let stevilo_inverzij_suite =
  {
    name = "stevilo_inverzij";
    fn = stevilo_inverzij;
    cases =
      [
        { input = []; expected_output = Ok 0; description = "Prazen seznam" };
        { input = [ 1 ]; expected_output = Ok 0; description = "En element" };
        {
          input = [ 3; 1; 4; 2 ];
          expected_output = Ok 3;
          description = "Primer iz navodil";
        };
        {
          input = [ 1; 2; 3; 4; 5 ];
          expected_output = Ok 0;
          description = "Urejen seznam";
        };
        {
          input = [ 5; 4; 3; 2; 1 ];
          expected_output = Ok 10;
          description = "Padajoč seznam";
        };
        {
          input = [ 2; 2; 1; 2 ];
          expected_output = Ok 2;
          description = "Enaki elementi";
        };
        {
          input = [ 4; 4; 4; 4 ];
          expected_output = Ok 0;
          description = "Sami enaki elementi";
        };
        {
          input = psevdo 3000 10007;
          expected_output = Ok 2254095;
          description = "Psevdonaključen seznam s 3000 elementi";
        };
        {
          input = List.init 100000 (fun i -> 100000 - i);
          expected_output = Ok 4999950000;
          description = "Padajoč seznam s 100000 elementi";
        };
      ];
  }

let stevilo_inverzij_nizov_suite =
  {
    name = "stevilo_inverzij (nizi)";
    fn = stevilo_inverzij;
    cases =
      [
        {
          input = [ "c"; "a"; "b" ];
          expected_output = Ok 2;
          description = "Seznam nizov";
        };
      ];
  }

let delne_vsote_suite =
  {
    name = "delne_vsote";
    fn = delne_vsote;
    cases =
      [
        { input = []; expected_output = Ok [ 0 ]; description = "Prazen seznam" };
        { input = [ 5 ]; expected_output = Ok [ 0; 5 ]; description = "En element" };
        {
          input = [ 3; -1; 2 ];
          expected_output = Ok [ 0; 3; 2; 4 ];
          description = "Primer iz navodil";
        };
        {
          input = [ -1; -1; -1 ];
          expected_output = Ok [ 0; -1; -2; -3 ];
          description = "Sama negativna števila";
        };
        {
          input = List.init 100000 (fun _ -> 1);
          expected_output = Ok (List.init 100001 (fun i -> i));
          description = "Dolg seznam s 100000 elementi";
        };
      ];
  }

let stevilo_parov_do_suite =
  {
    name = "stevilo_parov_do";
    fn = uncurry_f_3 stevilo_parov_do;
    cases =
      [
        {
          input = (0, [], [ 1; 2 ]);
          expected_output = Ok 0;
          description = "Prvi seznam je prazen";
        };
        {
          input = (0, [ 1; 2 ], []);
          expected_output = Ok 0;
          description = "Drugi seznam je prazen";
        };
        {
          input = (1, [ 1; 2; 4 ], [ 2; 3; 5 ]);
          expected_output = Ok 6;
          description = "Primer iz navodil";
        };
        {
          input = (0, [ 2; 2 ], [ 2; 2 ]);
          expected_output = Ok 4;
          description = "Enaki elementi";
        };
        {
          input = (-1, [ 1; 2 ], [ 1; 2 ]);
          expected_output = Ok 1;
          description = "Negativna meja";
        };
        {
          input = (-10, [ 1; 2; 3 ], [ 1; 2; 3 ]);
          expected_output = Ok 0;
          description = "Noben par ne ustreza";
        };
        {
          input = (100, [ 1; 2; 3 ], [ -5; 0 ]);
          expected_output = Ok 6;
          description = "Vsi pari ustrezajo";
        };
        {
          input = (0, List.init 100000 (fun i -> i), List.init 100000 (fun i -> i));
          expected_output = Ok 5000050000;
          description = "Dolga seznama s 100000 elementi";
        };
        {
          input =
            (-50000, List.init 100000 (fun i -> i), List.init 100000 (fun i -> i));
          expected_output = Ok 1250025000;
          description = "Dolga seznama z negativno mejo";
        };
      ];
  }

let stevilo_podseznamov_z_vsoto_suite =
  {
    name = "stevilo_podseznamov_z_vsoto";
    fn = uncurry_f_3 stevilo_podseznamov_z_vsoto;
    cases =
      [
        {
          input = (0, 0, []);
          expected_output = Ok 0;
          description = "Prazen seznam";
        };
        {
          input = (1, 3, [ 2; -1; 3; -4 ]);
          expected_output = Ok 4;
          description = "Primer iz navodil";
        };
        {
          input = (5, 5, [ 5 ]);
          expected_output = Ok 1;
          description = "En element na meji";
        };
        {
          input = (1, 4, [ 5 ]);
          expected_output = Ok 0;
          description = "En element zunaj intervala";
        };
        {
          input = (0, 0, [ 0; 0; 0 ]);
          expected_output = Ok 6;
          description = "Same ničle";
        };
        {
          input = (6, 6, [ 1; 2; 3 ]);
          expected_output = Ok 1;
          description = "Ustreza le celoten seznam";
        };
        {
          input = (2, 2, [ 1; 1; 1; 1 ]);
          expected_output = Ok 3;
          description = "Same enice";
        };
        {
          input = (-3, -1, [ -1; -2; 4; -3 ]);
          expected_output = Ok 6;
          description = "Negativne meje";
        };
        {
          input = (-1, 1, [ 1; -1; 1; -1 ]);
          expected_output = Ok 10;
          description = "Vsi podseznami ustrezajo";
        };
        {
          input = (1, 3, [ 3; -2; 1; 2; -1; 3 ]);
          expected_output = Ok 13;
          description = "Mešan seznam";
        };
        {
          input = (-20, 20, spremembe 3000);
          expected_output = Ok 60029;
          description = "Psevdonaključen seznam s 3000 elementi";
        };
        {
          input = (-100, 100, spremembe 100000);
          expected_output = Ok 9944767;
          description = "Psevdonaključen seznam s 100000 elementi";
        };
        {
          input = (0, 0, spremembe 100000);
          expected_output = Ok 49498;
          description = "Vsota nič na dolgem seznamu";
        };
      ];
  }

let produkti_polinomov =
  [
    {
      input = ([ 1; 1 ], [ 1; 1 ]);
      expected_output = Ok [ 1; 2; 1 ];
      description = "Kvadrat 1 + x";
    };
    {
      input = ([], [ 1; 2 ]);
      expected_output = Ok [];
      description = "Prvi polinom je ničelni";
    };
    {
      input = ([ 1; 2 ], []);
      expected_output = Ok [];
      description = "Drugi polinom je ničelni";
    };
    {
      input = ([ 2 ], [ 1; 0; 3 ]);
      expected_output = Ok [ 2; 0; 6 ];
      description = "Množenje s konstanto";
    };
    {
      input = ([ 1; -1 ], [ 1; 1 ]);
      expected_output = Ok [ 1; 0; -1 ];
      description = "Razlika kvadratov";
    };
    {
      input = ([ 1; 1; 1 ], [ 1; -1 ]);
      expected_output = Ok [ 1; 0; 0; -1 ];
      description = "Razlika kubov";
    };
    {
      input = ([ 0; 1 ], [ 0; 0; 1 ]);
      expected_output = Ok [ 0; 0; 0; 1 ];
      description = "Produkt potenc x";
    };
    {
      input = ([ 1; 2; 3 ], [ 4; 5; 6 ]);
      expected_output = Ok [ 4; 13; 28; 27; 18 ];
      description = "Dva kvadratna polinoma";
    };
    {
      input = ([ 1; 2; 3; 4; 5; 6; 7 ], [ -1; 0; 2 ]);
      expected_output = Ok [ -1; -2; -1; 0; 1; 2; 3; 12; 14 ];
      description = "Polinoma različnih stopenj";
    };
  ]

let razcepi_suite =
  {
    name = "razcepi";
    fn = uncurry_f_2 razcepi;
    cases =
      [
        {
          input = (2, [ 3; 0; 0; 2; 1 ]);
          expected_output = Ok ([ 3 ], [ 0; 2; 1 ]);
          description = "Primer iz navodil";
        };
        {
          input = (2, [ 1; 2; 3; 4 ]);
          expected_output = Ok ([ 1; 2 ], [ 3; 4 ]);
          description = "Razcep na polovici";
        };
        {
          input = (5, [ 1; 2 ]);
          expected_output = Ok ([ 1; 2 ], []);
          description = "Polinom je krajši od k";
        };
        {
          input = (3, [ 1; 2; 3 ]);
          expected_output = Ok ([ 1; 2; 3 ], []);
          description = "Dolžina polinoma je enaka k";
        };
        {
          input = (1, [ 0; 0; 5 ]);
          expected_output = Ok ([], [ 0; 5 ]);
          description = "Zgornji del se začne z ničlo";
        };
        {
          input = (0, [ 1; 2 ]);
          expected_output = Ok ([], [ 1; 2 ]);
          description = "Razcep pri k = 0";
        };
        {
          input = (1, []);
          expected_output = Ok ([], []);
          description = "Ničelni polinom";
        };
        {
          input = (2, [ 0; 0; 7 ]);
          expected_output = Ok ([], [ 7 ]);
          description = "Spodnji del je ničelni polinom";
        };
      ];
  }

let karacuba_suite =
  {
    name = "karacuba";
    fn = uncurry_f_2 karacuba;
    cases =
      produkti_polinomov
      @ [
          {
            input = (polinom_a, polinom_b);
            expected_output = Ok (zmnozi_tabelaricno polinom_a polinom_b);
            description = "Polinoma stopenj 1000 in 777";
          };
          {
            input = ([ 1; 1 ], polinom_a);
            expected_output = Ok (zmnozi_tabelaricno [ 1; 1 ] polinom_a);
            description = "Polinoma zelo različnih stopenj";
          };
          {
            input = (List.init 2048 (fun _ -> 1), List.init 2048 (fun _ -> 1));
            expected_output =
              Ok (List.init 4095 (fun i -> if i < 2048 then i + 1 else 4095 - i));
            description = "Polinoma z 2048 enicami";
          };
        ];
  }

let stevilo_pojavitev_suite =
  {
    name = "stevilo_pojavitev";
    fn = uncurry_f_2 stevilo_pojavitev;
    cases =
      [
        {
          input = (2, [ 1; 2; 3; 2 ]);
          expected_output = Ok 2;
          description = "Primer iz navodil";
        };
        { input = (2, []); expected_output = Ok 0; description = "Prazen seznam" };
        { input = (5, [ 1; 2; 3 ]); expected_output = Ok 0; description = "Elementa ni" };
        { input = (7, [ 7; 7; 7 ]); expected_output = Ok 3; description = "Sami enaki elementi" };
      ];
  }

(* Večinski element, izračunan neodvisno z urejanjem. *)
let vecinski_z_urejanjem xs =
  let n = List.length xs in
  (* bloki enakih elementov v urejenem seznamu *)
  let rec bloki = function
    | [] -> []
    | x :: ys -> (
        match bloki ys with
        | (y, k) :: ostali when y = x -> (x, k + 1) :: ostali
        | ostali -> (x, 1) :: ostali)
  in
  List.fold_left
    (fun najden (x, k) -> if 2 * k > n then Some x else najden)
    None
    (bloki (List.sort compare xs))

let vecinski_element_suite =
  {
    name = "vecinski_element";
    fn = vecinski_element;
    cases =
      [
        {
          input = [ 3; 1; 3; 2; 3 ];
          expected_output = Ok (Some 3);
          description = "Primer iz navodil (1)";
        };
        {
          input = [ 3; 1; 3; 2 ];
          expected_output = Ok None;
          description = "Primer iz navodil (2)";
        };
        { input = []; expected_output = Ok None; description = "Prazen seznam" };
        { input = [ 4 ]; expected_output = Ok (Some 4); description = "En element" };
        { input = [ 4; 5 ]; expected_output = Ok None; description = "Dva različna elementa" };
        {
          input = [ 1; 2; 2; 1; 1 ];
          expected_output = Ok (Some 1);
          description = "Večinski element je na robovih";
        };
        {
          input = [ 2; 2; 1; 1; 3; 3; 3 ];
          expected_output = Ok None;
          description = "Največ pojavitev, a ne večina";
        };
        {
          input = [ 1; 2; 5; 5; 5; 3; 5 ];
          expected_output = Ok (Some 5);
          description = "Večinski le v desni polovici";
        };
        {
          input = List.init 100001 (fun i -> if i mod 2 = 0 then 7 else i);
          expected_output = Ok (Some 7);
          description = "100001 elementov, večinski na sodih mestih";
        };
        {
          input = List.init 100000 (fun i -> if i < 50000 then 7 else 8);
          expected_output = Ok None;
          description = "100000 elementov, dva enako pogosta";
        };
        {
          input = psevdo 2000 3;
          expected_output = Ok (vecinski_z_urejanjem (psevdo 2000 3));
          description = "Psevdonaključen seznam s tremi vrednostmi";
        };
      ];
  }

let vecinski_element_nizov_suite =
  {
    name = "vecinski_element (nizi)";
    fn = vecinski_element;
    cases =
      [
        {
          input = [ "da"; "ne"; "da" ];
          expected_output = Ok (Some "da");
          description = "Seznam nizov";
        };
      ];
  }

let stevilo_nacinov_suite =
  {
    name = "stevilo_nacinov";
    fn = uncurry_f_2 stevilo_nacinov;
    cases =
      [
        {
          input = ([ 1; 2 ], 4);
          expected_output = Ok 5;
          description = "Primer iz navodil";
        };
        {
          input = ([ 1; 2 ], 0);
          expected_output = Ok 1;
          description = "Nič stopnic";
        };
        {
          input = ([ 2 ], 3);
          expected_output = Ok 0;
          description = "Ne moremo priti na vrh";
        };
        {
          input = ([], 3);
          expected_output = Ok 0;
          description = "Brez korakov";
        };
        {
          input = ([], 0);
          expected_output = Ok 1;
          description = "Nič stopnic brez korakov";
        };
        {
          input = ([ 1; 3; 5 ], 10);
          expected_output = Ok 47;
          description = "Koraki 1, 3 in 5";
        };
        {
          input = ([ 3; 1 ], 4);
          expected_output = Ok 3;
          description = "Koraki niso urejeni";
        };
        {
          input = ([ 1; 2; 3 ], 30);
          expected_output = Ok 53798080;
          description = "Koraki 1, 2 in 3 do višine 30";
        };
        {
          input = ([ 1; 2 ], 80);
          expected_output = Ok 37889062373143906;
          description = "Koraki 1 in 2 do višine 80";
        };
      ];
  }

let stevilo_razclenitev_suite =
  {
    name = "stevilo_razclenitev";
    fn = uncurry_f_2 stevilo_razclenitev;
    cases =
      [
        {
          input = ([ 1; 2; 5 ], 5);
          expected_output = Ok 4;
          description = "Primer iz navodil";
        };
        {
          input = ([ 5; 2; 1 ], 5);
          expected_output = Ok 4;
          description = "Kovanci v drugem vrstnem redu";
        };
        {
          input = ([ 2 ], 3);
          expected_output = Ok 0;
          description = "Zneska ne moremo plačati";
        };
        {
          input = ([ 3; 7 ], 0);
          expected_output = Ok 1;
          description = "Znesek 0";
        };
        {
          input = ([], 0);
          expected_output = Ok 1;
          description = "Znesek 0 brez kovancev";
        };
        {
          input = ([], 4);
          expected_output = Ok 0;
          description = "Pozitiven znesek brez kovancev";
        };
        {
          input = ([ 3; 5; 7 ], 100);
          expected_output = Ok 55;
          description = "Kovanci 3, 5 in 7";
        };
        {
          input = ([ 1; 2; 3 ], 100);
          expected_output = Ok 884;
          description = "Kovanci 1, 2 in 3";
        };
        {
          input = ([ 1; 2; 5; 10; 20; 50; 100; 200 ], 200);
          expected_output = Ok 73682;
          description = "Evrski kovanci";
        };
      ];
  }

let najmanj_kovancev_primeri =
  [
    ([ 1; 3; 4 ], 6, Some 2, "Primer iz navodil");
    ([ 2 ], 3, None, "Zneska ne moremo plačati");
    ([ 1; 2; 5 ], 0, Some 0, "Znesek 0");
    ([], 0, Some 0, "Znesek 0 brez kovancev");
    ([], 5, None, "Pozitiven znesek brez kovancev");
    ([ 5; 10 ], 3, None, "Vsi kovanci so večji od zneska");
    ([ 1; 5; 10; 25 ], 63, Some 6, "Ameriški kovanci");
    ([ 7; 3 ], 20, Some 4, "Kovanci 7 in 3");
    ([ 4; 6; 9 ], 23, Some 4, "Kovanci 4, 6 in 9");
    ([ 4; 6; 9 ], 11, None, "Kovanci 4, 6 in 9, neplačljiv znesek");
    ([ 1; 5; 12; 19 ], 1000, Some 53, "Velik znesek");
    ([ 6; 10; 15 ], 1000, Some 67, "Velik znesek brez enic");
  ]

let najmanj_kovancev_suite =
  {
    name = "najmanj_kovancev";
    fn = uncurry_f_2 najmanj_kovancev;
    cases =
      List.map
        (fun (kovanci, znesek, rezultat, opis) ->
          {
            input = (kovanci, znesek);
            expected_output = Ok rezultat;
            description = opis;
          })
        najmanj_kovancev_primeri;
  }

let kovanci_za_suite =
  {
    name = "kovanci_za";
    fn =
      (fun (kovanci, znesek) ->
        preveri_kovance kovanci znesek (kovanci_za kovanci znesek));
    cases =
      List.map
        (fun (kovanci, znesek, rezultat, opis) ->
          {
            input = (kovanci, znesek);
            expected_output = Ok (Option.map (fun n -> (n, true)) rezultat);
            description = opis;
          })
        najmanj_kovancev_primeri;
  }

let dolzina_nsp_suite =
  {
    name = "dolzina_nsp";
    fn = uncurry_f_2 dolzina_nsp;
    cases =
      List.map
        (fun (niz1, niz2, opis) ->
          {
            input = (niz1, niz2);
            expected_output = Ok (nsp_s_tabelo niz1 niz2);
            description = opis;
          })
        pari_nizov
      @ [
          {
            input = ("ABCBDAB", "BDCABA");
            expected_output = Ok 4;
            description = "Primer iz navodil (znana vrednost)";
          };
        ];
  }

let nsp_suite =
  {
    name = "nsp";
    fn =
      (fun (niz1, niz2) ->
        let skupno = nsp niz1 niz2 in
        ( String.length skupno,
          je_podzaporedje skupno niz1 && je_podzaporedje skupno niz2 ));
    cases =
      List.map
        (fun (niz1, niz2, opis) ->
          {
            input = (niz1, niz2);
            expected_output = Ok (nsp_s_tabelo niz1 niz2, true);
            description = opis;
          })
        pari_nizov;
  }

;;

run_suite razpolovi_suite true;;
run_suite zlij_in_prestej_suite true;;
run_suite stevilo_inverzij_suite true;;
run_suite stevilo_inverzij_nizov_suite true;;
run_suite delne_vsote_suite true;;
run_suite stevilo_parov_do_suite true;;
run_suite stevilo_podseznamov_z_vsoto_suite true;;
run_suite razcepi_suite true;;
run_suite karacuba_suite true;;
run_suite stevilo_pojavitev_suite true;;
run_suite vecinski_element_suite true;;
run_suite vecinski_element_nizov_suite true;;
run_suite stevilo_nacinov_suite true;;
run_suite stevilo_razclenitev_suite true;;
run_suite najmanj_kovancev_suite true;;
run_suite kovanci_za_suite true;;
run_suite dolzina_nsp_suite true;;
run_suite nsp_suite true
