(* ::Package:: *)
(* Laboratory Work No. 6 - Hash Functions and Digital Signatures
   Daniel Moisei, FAF-241 (k = 17  ->  i = (17 mod 24) + 1 = 18)

   Task 2: RSA digital signature (n >= 3072 bits) with hash #18 -> RipeMD-256
   Task 3: ElGamal digital signature (2048-bit p, g = 2) with hash #18 -> RipeMD-160

   Run in Wolfram Cloud (https://www.wolframcloud.com, free account -> New Notebook)
   or in Wolfram Mathematica. Paste each CELL below into its own notebook cell,
   press Shift+Enter, and take the screenshot named in the CELL header
   (input + output visible). *)


(* ===================== CELL 1  ->  fig01_message_lab2.png ===================== *)
(* Student index k = 17 gives hash index i = (k mod 24) + 1 = 18 in both tables;
   message m is the decrypted Variant 17 plaintext obtained in Laboratory Work No. 2 *)
kStudent  = 17;
hashIndex = Mod[kStudent, 24] + 1;

messageLab2 = StringJoin[
  "Had the President recommended his own system to Secretary of State James Madison, he would ",
  "have endowed his country with a method of secret communication that would almost certainly ",
  "have withstood any cryptanalytic attack of those days. Instead he appears to have filed and ",
  "forgotten it. It was not rediscovered among his papers in the Library of Congress until 1922, ",
  "coincidentally the year the U.S. Army adopted an almost identical device that had been independently ",
  "invented. Later, other branches of the American government used the Jefferson system, generally ",
  "slightly modified, and it often defeated the best efforts of the 20th-century cryptanalysts who tried ",
  "to break it down! To this day the Navy uses it.\n\n",
  "This is a remarkable longevity. So important is his system that it confers upon Jefferson the title ",
  "of Father of American Cryptography.\n\n",
  "Charles Wheatstone had a remarkably fertile mind. He constructed an electric telegraph before ",
  "Morse did, invented the concertina, improved the dynamo, studied underwater telegraphy, produced ",
  "some of the first stereoscopic drawings, published half a dozen papers on acoustics, discussed ",
  "phonetics and hypothetical speaking machines in print, conducted numerous electrical experiments, ",
  "and popularized a method for the extremely accurate measurement of electrical resistance now in ",
  "frequent use and called the \"Wheatstone bridge.\" His work was highly enough regarded for him to be ",
  "elected a fellow of the Royal Society and to be knighted. He was nominally professor of experimental ",
  "philosophy at King's College, London, but was so excessively shy that he hardly ever actually lectured.\n\n",
  "Another of his inventions was a cipher for secrecy in telegraphy, which, however, carries the name ",
  "of his friend Lyon Playfair, first Baron Playfair of St. Andrews. A scientist and public figure of ",
  "Victorian England, Playfair was at one time or another deputy speaker of the House of Commons, ",
  "postmaster general, and president of the British Association for the Advancement of Science.\n\n",
  "Playfair demonstrated what he called \"Wheatstone's newly-discovered symmetrical cipher\" at a dinner ",
  "in January, 1854, given by the president of the governing council, Lord Granville. One of the guests ",
  "was Queen Victoria's husband, Prince Albert; another was the Home Secretary and future Prime ",
  "Minister, Lord Palmerston. Playfair explained the system to him, and, while in Dublin a few days later, ",
  "received two short letters in the cipher from Palmerston and Granville, showing that both had readily ",
  "mastered it."];

(* modified message (one character changed) used later to verify tamper rejection *)
tamperedMessage = StringReplacePart[messageLab2, "X", {1, 1}];

(* prints a long integer as "first digits...last digits (bits)" so it fits on screen *)
show[x_Integer] := With[{s = IntegerString[x]},
  If[StringLength[s] <= 36,
    s <> "  (" <> ToString[IntegerLength[x, 2]] <> " bits)",
    StringTake[s, 15] <> "..." <> StringTake[s, -15] <>
    "  (" <> ToString[IntegerLength[x, 2]] <> " bits)"]];

{"k" -> kStudent, "i = (k mod 24) + 1" -> hashIndex,
 "Task 2 hash (#18)" -> "RipeMD-256", "Task 3 hash (#18)" -> "RipeMD-160",
 "length (bytes)" -> StringLength[messageLab2],
 "preview" -> StringTake[messageLab2, 75] <> "..."} // Column


(* ===================== CELL 2  ->  fig02_ripemd256_hash.png ===================== *)
(* Task 2 hash (#18): RipeMD-256 (Dobbertin, Bosselaers, Preneel 1996).
   Wolfram's built-in Hash[] includes "RIPEMD160" (used in Task 3), while RipeMD-256 is
   implemented here directly from the specification and verified on standard test vectors. *)
mask32 = 2^32 - 1;
not32[x_]    := BitXor[x, mask32];
rol32[x_, s_] := BitAnd[BitOr[BitShiftLeft[x, s], BitShiftRight[x, 32 - s]], mask32];

rmdF[1, x_, y_, z_] := BitXor[x, y, z];
rmdF[2, x_, y_, z_] := BitOr[BitAnd[x, y], BitAnd[not32[x], z]];
rmdF[3, x_, y_, z_] := BitXor[BitOr[x, not32[y]], z];
rmdF[4, x_, y_, z_] := BitOr[BitAnd[x, z], BitAnd[y, not32[z]]];

rmdRL = {
  {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15},
  {7, 4, 13, 1, 10, 6, 15, 3, 12, 0, 9, 5, 2, 14, 11, 8},
  {3, 10, 14, 4, 9, 15, 8, 1, 2, 7, 0, 6, 13, 11, 5, 12},
  {1, 9, 11, 10, 0, 8, 12, 4, 13, 3, 7, 15, 14, 5, 6, 2}};
rmdRR = {
  {5, 14, 7, 0, 9, 2, 11, 4, 13, 6, 15, 8, 1, 10, 3, 12},
  {6, 11, 3, 7, 0, 13, 5, 10, 14, 15, 8, 12, 4, 9, 1, 2},
  {15, 5, 1, 3, 7, 14, 6, 9, 11, 8, 12, 2, 10, 0, 4, 13},
  {8, 6, 4, 1, 3, 11, 15, 0, 5, 12, 2, 13, 9, 7, 10, 14}};
rmdSL = {
  {11, 14, 15, 12, 5, 8, 7, 9, 11, 13, 14, 15, 6, 7, 9, 8},
  {7, 6, 8, 13, 11, 9, 7, 15, 7, 12, 15, 9, 11, 7, 13, 12},
  {11, 13, 6, 7, 14, 9, 13, 15, 14, 8, 13, 6, 5, 12, 7, 5},
  {11, 12, 14, 15, 14, 15, 9, 8, 9, 14, 5, 6, 8, 6, 5, 12}};
rmdSR = {
  {8, 9, 9, 11, 13, 15, 15, 5, 7, 7, 8, 11, 14, 14, 12, 6},
  {9, 13, 15, 7, 12, 8, 9, 11, 7, 7, 12, 7, 6, 15, 13, 11},
  {9, 7, 15, 11, 8, 6, 6, 14, 12, 13, 5, 14, 13, 13, 7, 5},
  {15, 5, 8, 11, 14, 14, 6, 14, 6, 9, 12, 9, 12, 5, 15, 8}};
rmdKL = {16^^00000000, 16^^5a827999, 16^^6ed9eba1, 16^^8f1bbcdc};
rmdKR = {16^^50a28be6, 16^^5c4dd124, 16^^6d703ef3, 16^^00000000};

ripemd256Hex[str_String] := Module[
  {bytes, bitLen, padZeros, lenBytes, padded, blocks, h, a, b, c, d, aa, bb, cc, dd, x, t, tp, outBytes},
  bytes    = Normal[StringToByteArray[str]];
  bitLen   = 8*Length[bytes];
  padZeros = Mod[55 - Length[bytes], 64];                      (* pad with 0x80 then 0x00 to 56 mod 64 *)
  lenBytes = Reverse[IntegerDigits[bitLen, 256, 8]];           (* 64-bit little-endian bit length      *)
  padded   = Join[bytes, {128}, ConstantArray[0, padZeros], lenBytes];
  blocks   = Partition[padded, 64];

  h = {16^^67452301, 16^^efcdab89, 16^^98badcfe, 16^^10325476,
       16^^76543210, 16^^fedcba98, 16^^89abcdef, 16^^01234567};

  Do[
    x = FromDigits[Reverse[#], 256] & /@ Partition[blk, 4];    (* sixteen 32-bit little-endian words *)
    {a, b, c, d, aa, bb, cc, dd} = h;
    Do[
      Do[
        t = rol32[BitAnd[a + rmdF[rnd, b, c, d] + x[[rmdRL[[rnd, j]] + 1]] + rmdKL[[rnd]], mask32],
                  rmdSL[[rnd, j]]];
        {a, d, c, b} = {d, c, b, t};
        tp = rol32[BitAnd[aa + rmdF[5 - rnd, bb, cc, dd] + x[[rmdRR[[rnd, j]] + 1]] + rmdKR[[rnd]], mask32],
                   rmdSR[[rnd, j]]];
        {aa, dd, cc, bb} = {dd, cc, bb, tp};
      , {j, 1, 16}];
      Switch[rnd, 1, {a, aa} = {aa, a}, 2, {b, bb} = {bb, b},
                  3, {c, cc} = {cc, c}, 4, {d, dd} = {dd, d}];
    , {rnd, 1, 4}];
    h = BitAnd[h + {a, b, c, d, aa, bb, cc, dd}, mask32];
  , {blk, blocks}];

  outBytes = Flatten[Reverse[IntegerDigits[#, 256, 4]] & /@ h];
  StringJoin[IntegerString[#, 16, 2] & /@ outBytes]
];

h256Hex      = ripemd256Hex[messageLab2];
h256Dec      = FromDigits[h256Hex, 16];                        (* decimal integer representation of hash *)
h256Tampered = FromDigits[ripemd256Hex[tamperedMessage], 16];
{"test \"\" ok"    -> (ripemd256Hex[""] == "02ba4c4e5f8ecd1877fc52d64d30e37a2d9774fb1e5d026380ae0168e3c5522d"),
 "test \"abc\" ok" -> (ripemd256Hex["abc"] == "afbd6e228b9d8cbbcef5ca2d03e6dba10ac0bc7dcbe4680e1e42d2e975459b65"),
 "RipeMD-256 (hex)" -> h256Hex,
 "RipeMD-256 (dec)" -> h256Dec,
 "hash bits"        -> IntegerLength[h256Dec, 2]} // Column


(* ===================== CELL 3  ->  fig03_rsa_keygen.png ===================== *)
(* Task 2 RSA key generation: two 1536-bit primes give a 3072-bit modulus n (>= 3072 bits) *)
rsaE = 65537;                                                  (* public exponent (Fermat prime F4) *)
While[True,
  rsaP   = RandomPrime[{2^1535, 2^1536 - 1}];                  (* secret 1536-bit prime p *)
  rsaQ   = RandomPrime[{2^1535, 2^1536 - 1}];                  (* secret 1536-bit prime q *)
  rsaN   = rsaP*rsaQ;                                          (* modulus n = p q *)
  rsaPhi = (rsaP - 1)*(rsaQ - 1);                              (* Euler's totient phi(n) *)
  (* repeat until p != q, n has at least 3072 bits and gcd(e, phi(n)) = 1 *)
  If[rsaP != rsaQ && IntegerLength[rsaN, 2] >= 3072 && GCD[rsaE, rsaPhi] == 1, Break[]]
];
rsaD = PowerMod[rsaE, -1, rsaPhi];                             (* private exponent d = e^-1 mod phi(n) *)
{"p" -> show[rsaP], "q" -> show[rsaQ], "n" -> show[rsaN], "d" -> show[rsaD],
 "bits(n) >= 3072" -> (IntegerLength[rsaN, 2] >= 3072),
 "gcd(e, phi)" -> GCD[rsaE, rsaPhi], "e*d mod phi" -> Mod[rsaE*rsaD, rsaPhi]} // Column


(* ===================== CELL 4  ->  fig04_rsa_sign_verify.png ===================== *)
(* Task 2 RSA signing with private key (n, d) and verification with public key (n, e) *)
rsaSig       = PowerMod[h256Dec, rsaD, rsaN];                  (* signature S = h^d mod n *)
rsaRecovered = PowerMod[rsaSig, rsaE, rsaN];                   (* verifier computes h' = S^e mod n *)
{"0 < h < n"              -> (0 < h256Dec < rsaN),
 "signature S"            -> show[rsaSig],
 "recovered h' = S^e"     -> rsaRecovered,
 "valid (h' == h)"        -> (rsaRecovered == h256Dec),
 "tampered msg valid?"    -> (rsaRecovered == h256Tampered)} // Column


(* ===================== CELL 5  ->  fig05_ripemd160_hash.png ===================== *)
(* Task 3 hash (#18): RipeMD-160 using Wolfram's built-in Hash[..., "RIPEMD160", ...] *)
h160Hex      = Hash[messageLab2, "RIPEMD160", "HexString"];
h160Dec      = FromDigits[h160Hex, 16];                        (* decimal integer representation *)
h160Tampered = FromDigits[Hash[tamperedMessage, "RIPEMD160", "HexString"], 16];
{"test \"abc\" ok"     -> (Hash["abc", "RIPEMD160", "HexString"] == "8eb208f7e05d987a9b044a8e98c6b087f15a0bfc"),
 "RipeMD-160 (hex)"    -> h160Hex,
 "RipeMD-160 (dec)"    -> h160Dec,
 "FromDigits == Hash"  -> (h160Dec == Hash[messageLab2, "RIPEMD160"]),
 "hash bits"           -> IntegerLength[h160Dec, 2]} // Column


(* ===================== CELL 6  ->  fig06_elgamal_keygen.png ===================== *)
(* Task 3 ElGamal parameters from the assignment (2048-bit prime p, generator g = 2) and key generation *)
p = FromDigits[StringJoin[
  "3231700607131100730015351347782516336248805713348907517458843413926980683413621000279205636264016468",
  "5458556357935330816928829023080573472625273554742461245741026202527916572972862706300325263428213145",
  "7669314142236542209411113486299916574782680342305530863490506355577122191878903327295696961297438562",
  "4174123623722519734640269185579776797682301462539793305801522685873076119753243646747585546071504389",
  "6844940366130497697812854295958659597567051283852132784468522925504568272879113720098931873959143374",
  "1758378260002780349731985520606075332341226032546840881200311059074842810039949669561196969562486290",
  "32338072839127039"]];
g = 2;
elgX = RandomInteger[{2, p - 2}];                              (* secret signing key x, 1 < x < p - 1 *)
elgY = PowerMod[g, elgX, p];                                   (* public verification key y = g^x mod p *)
{"bits(p)" -> IntegerLength[p, 2], "PrimeQ[p]" -> PrimeQ[p], "g" -> g,
 "private key x" -> show[elgX], "public key y" -> show[elgY]} // Column


(* ===================== CELL 7  ->  fig07_elgamal_sign_verify.png ===================== *)
(* Task 3 ElGamal signature generation (r, s) and verification: y^r * r^s == g^h (mod p) *)
While[True,
  elgK = RandomInteger[{2, p - 2}];                            (* ephemeral secret k coprime to p - 1 *)
  If[GCD[elgK, p - 1] == 1,
    elgR    = PowerMod[g, elgK, p];                            (* r = g^k mod p *)
    elgKInv = PowerMod[elgK, -1, p - 1];                       (* k^-1 mod (p - 1) *)
    elgS    = Mod[(h160Dec - elgX*elgR)*elgKInv, p - 1];       (* s = (h - x*r)*k^-1 mod (p - 1) *)
    If[elgS != 0, Break[]]                                     (* standard requirement: s != 0 *)
  ]
];
(* verification with public key (p, g, y): check 0 < r < p, 0 < s < p - 1 and y^r * r^s = g^h (mod p) *)
lhsVerify      = Mod[PowerMod[elgY, elgR, p]*PowerMod[elgR, elgS, p], p];
rhsVerify      = PowerMod[g, h160Dec, p];
rhsTampered    = PowerMod[g, h160Tampered, p];
rangeValid     = (0 < elgR < p) && (0 < elgS < p - 1);
{"gcd(k, p - 1)"       -> GCD[elgK, p - 1],
 "0 < h < p - 1"       -> (0 < h160Dec < p - 1),
 "r = g^k mod p"       -> show[elgR],
 "s"                   -> show[elgS],
 "lhs = y^r r^s mod p" -> show[lhsVerify],
 "rhs = g^h mod p"     -> show[rhsVerify],
 "valid signature?"    -> (rangeValid && lhsVerify == rhsVerify),
 "tampered msg valid?" -> (rangeValid && lhsVerify == rhsTampered)} // Column


(* ===================== CELL 8  ->  no screenshot, copy the output ===================== *)
(* Full values for the report appendix. Copy the whole output text into
   reports/LAB6/wolfram_output.txt (or open the link printed by CloudExport and save it). *)
line[label_, v_] := label <> " = " <> If[IntegerQ[v], IntegerString[v], ToString[v]];
dump = StringRiffle[{
    line["Student number k", kStudent],
    line["Hash index i = (k mod 24) + 1", hashIndex],
    line["Message length (bytes)", StringLength[messageLab2]],
    line["Task 2 hash algorithm", "RipeMD-256"],
    line["Task 2 hash (hex)", h256Hex],
    line["Task 2 hash (decimal)", h256Dec],
    line["RSA p", rsaP], line["RSA q", rsaQ], line["RSA n", rsaN], line["RSA phi(n)", rsaPhi],
    line["RSA e", rsaE], line["RSA d", rsaD],
    line["RSA signature S", rsaSig], line["RSA recovered hash h'", rsaRecovered],
    line["RSA signature valid", rsaRecovered == h256Dec],
    line["Task 3 hash algorithm", "RipeMD-160"],
    line["Task 3 hash (hex)", h160Hex],
    line["Task 3 hash (decimal)", h160Dec],
    line["ElGamal prime p", p], line["ElGamal generator g", g],
    line["ElGamal private key x", elgX], line["ElGamal public key y", elgY],
    line["ElGamal ephemeral k", elgK], line["ElGamal k^-1 mod (p-1)", elgKInv],
    line["ElGamal signature r", elgR], line["ElGamal signature s", elgS],
    line["ElGamal verify LHS (y^r * r^s mod p)", lhsVerify],
    line["ElGamal verify RHS (g^h mod p)", rhsVerify],
    line["ElGamal signature valid", rangeValid && lhsVerify == rhsVerify]}, "\n"];
CloudExport[dump, "Text", "lab6_values.txt"]   (* in desktop Mathematica use:  Export["lab6_values.txt", dump] *)
dump
