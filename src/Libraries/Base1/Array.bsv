package Array;

// TODO XXX primArrayNewU could be replaced with bracket syntax
// TODO XXX this file needs more comments
// TODO XXX remove all reference to right and left, and change to 0th and Nth

import List::*;


// Map starting at the Nth element
function Array#(res_T) map(function res_T f(any_T x), Array#(any_T) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln)) begin
    function res_T mkElem(Integer i);
      return f(primArraySelect(v, i));
    endfunction
    return primArrayGen(ln, mkElem);
  end
  else begin
    Array#(res_T) resv = primArrayNewU(ln);

    for(Integer i = (ln - 1); i >= 0; i = i - 1)
      resv[i] = f(v[i]);

    return resv;
  end

endfunction

// A fold function,  starting at the Nth element
function res_T foldr(function res_T f(any_T x, res_T y), res_T start, Array#(any_T) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln))
    return primArrayFoldr(f, start, v);
  else begin
    res_T temp = start;

    for(Integer i = (ln - 1); i >= 0; i = i - 1)
      temp = f(v[i], temp);

    return temp;
  end

endfunction

// A scan operation starting the Nth operation
function Array#(res_T) scanr(function res_T f(any_T x, res_T y), res_T start, Array#(any_T) v);

  Integer ln = arrayLength(v);
  Array#(res_T) resv = primArrayNewU(ln + 1);
  resv[ln] = start;

  for(Integer i = (ln - 1); i >= 0; i = i - 1)
    resv[i] = f(v[i], resv[i + 1]);

  return resv;

endfunction

// a fold 1 function starting at Nth element
function any_T foldr1(function any_T f(any_T x, any_T y), Array#(any_T) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln))
    return primArrayFold1(f, v);
  else begin
    any_T temp = v[ln - 1];

    for(Integer i = (ln - 2); i >= 0; i = i - 1)
      temp = f(v[i], temp);

    return temp;
  end

endfunction

// a fold function starting from 0th index
function res_T foldl(function res_T f(res_T x, any_T y), res_T start, Array#(any_T) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln))
    return primArrayFoldl(f, start, v);
  else begin
    res_T temp = start;

    for(Integer i = 0; i < ln; i = i + 1)
      temp = f(temp, v[i]);

    return temp;
  end

endfunction


// a fold function starting from 0th index
function any_T fold(function any_T f(any_T x, any_T y), Array#(any_T) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln))
    return primArrayFold1(f, v);
  else if(ln == 0)
     return error("Vector.Fold: Zero length Vector");
  else if (ln == 1)
    return (v[0]);
  else
    begin

      Integer nln = div(ln+1,2);

      Array#(any_T) temp = primArrayNewU(nln);

      for(Integer i = 0; i < div(ln,2); i = i + 1)
        temp[i] = f(v[2*i], v[2*i+1]);
      if (nln != div(ln,2))
        temp[nln-1] = v[ln-1];
      return fold(f, temp);
    end


/**/
/*
if(ln == 0)
     return error("Vector.Fold: Zero length Vector");
  else if (ln == 1)
    return (v[0]);
  else
    begin
      Integer nln = div(ln+1,2);
      while (nln != 1)
        begin
          for(Integer i = 0; i < div(ln,2); i = i + 1)
            v[i] = f(v[2*i], v[2*i+1]);
          if (nln != div(ln,2))
            v[nln-1] = v[ln-1];
          ln = nln;
          nln = div(nln + 1,2);
        end
      return v[0];
    end
*/

endfunction


// a fold 1 functions, starting at
function any_T foldl1(function any_T f(any_T x, any_T y), Array#(any_T) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln))
    return primArrayFold1(f, v);
  else begin
    any_T temp = v[0];

    for(Integer i = 1; i < ln; i = i + 1)
      temp = f(temp, v[i]);

    return temp;
  end

endfunction

// a scan 1 from the 0th element
function Array#(res_T) scanl(function res_T f(res_T x, any_T y), res_T start, Array#(any_T) v);

  Integer ln = arrayLength(v) + 1;
  Array#(res_T) resv = primArrayNewU(ln);
  resv[0] = start;

  for(Integer i = 1; i < ln; i = i + 1)
    resv[i] = f(resv[i - 1], v[i - 1]);

  return resv;

endfunction

// Pack
function Bit#(vsz) packArray(Array#(any_T) v)
  provisos
         (Bits#(any_T, sz));

   if (isStaticInteger(valueOf(vsz)) && (valueOf(vsz) == 0)) begin
     if (isStaticInteger(valueOf(sz)) && (valueOf(sz) == 0))
       return 0;
     else if (isStaticInteger(arrayLength(v)) && (arrayLength(v) == 0))
       return 0;
     else if (isStaticInteger(valueOf(sz)) && isStaticInteger(arrayLength(v)))
       return error ("Zero result vector when non-zero size expected!");
     else
       return primArrayPack(map(pack, v));
   end
   else if (isStaticInteger(valueOf(sz)) && (valueOf(sz) == 0))
     return 0;
   else begin
     Integer inferLength = div(valueOf(vsz), valueOf(sz));

     if (!isStaticInteger(inferLength)) begin
       return primArrayPack(map(pack, v));
     end
     else begin

       function Bit#(m) flatN(Integer n, Array#(Bit#(k)) b);

         if (n == inferLength)
           return 0;
         else
           return (flatN(n+1, b) << (valueOf(k))) | b[n][(valueOf(k) - 1):0];
       endfunction

       if (inferLength > 0)
       begin
         Array#(Bit#(sz)) packedArray = primArrayNewU(inferLength);
         for(Integer i = inferLength - 1; i >= 0; i = i - 1)
           packedArray[i] = pack(v[i]);

         return flatN(0, packedArray);
       end
       else
         return error ("Result vector too short for pack!");
     end
   end
   //cannot take length because array might be _, which includes using primArrayMap
   //return flatN(arrayLength(v), map(pack, v));
   //return flatN(arrayLength(v), reverse(map(pack, v)));

endfunction

// Unpack
function Array#(any_T) unpackArray(Bit#(n) bts, Integer ln)
  provisos
          (Bits#(any_T, sz));

 Integer k = valueOf(sz);

 if (!isStaticInteger(ln)) begin
   function any_T mkElem(Integer i);
     if (isStaticInteger(k) && (k == 0))
       return unpack(0);
     else begin
       Bit#(sz) v = bts[((i*k)+k-1):(i*k)];
       return unpack(v);
     end
   endfunction
   return primArrayGen(ln, mkElem);
 end
 else begin
   Array#(any_T) res = primArrayNewU(ln);

   for (Integer i = (ln - 1); i >= 0; i = i - 1) begin
     Bit#(sz) v = bts[((i*k)+k-1):(i*k)];
     res[i] = unpack(v);
   end

   return(res);
 end

endfunction


function Array#(any_T) takeAt(Array#(any_T) v, Integer hi, Integer lo);

  Integer ln = hi - lo + 1;
  if (primIsConcreteInteger(ln) == 0) begin
    function any_T mkElem(Integer x);
      return primArraySelect(v, x + lo);
    endfunction
    return primArrayGen(ln, mkElem);
  end
  else if (ln > 0)
  begin
    Array#(any_T) resv = primArrayNewU(ln);

    for (Integer x = 0; x < ln; x = x + 1)
      resv[x] = v[x + lo];

    return resv;
  end
  else return primArrayNewU(0);

endfunction


function Array#(any_T) genWith(Integer n, function any_T initfun(Integer k));

  Array#(any_T) arr = primArrayNewU(n);

  for (Integer x = (n - 1); x >= 0; x = x - 1)
    arr[x] = initfun(x);

  return arr;

endfunction


//implicitly reverse list
function List#(any_T) arrayToList(Array#(any_T) v);

   List#(any_T) res = Nil;

   Integer ln = arrayLength(v);

   for (Integer x = (ln - 1); x >= 0; x = x - 1)
     res = cons(v[x], res);

   return res;

endfunction

//implicitly reverse list
function Array#(any_T) listToArray(List#(any_T) l);

   Integer ln = length(l);
   Array#(any_T) res = primArrayNewU(ln);

   for (Integer x = 0; x < ln; x = x + 1)
   begin
     res[x] = head(l);
     l = tail(l);
   end

   return res;

endfunction


function Array#(any_T) append(Array#(any_T) v1, Array#(any_T) v2);

   Integer ln1 = arrayLength(v1);
   Integer ln2 = arrayLength(v2);
   if (!isStaticInteger(ln1) || !isStaticInteger(ln2)) begin
     function any_T mkElem(Integer x);
       return (x < ln2) ? primArraySelect(v2, x) : primArraySelect(v1, x - ln2);
     endfunction
     return primArrayGen(ln1 + ln2, mkElem);
   end
   else begin
     Array#(any_T) res = primArrayNewU(ln1 + ln2);

     for (Integer x = (ln1 - 1); x >= 0; x = x - 1)
       res[x + ln2] = v1[x];

     for (Integer x = (ln2 - 1); x >= 0; x = x - 1)
       res[x] = v2[x];

     return res;
   end

endfunction


function Array#(any_T) concat(Array#(Array#(any_T)) v);

   Integer ln1 = arrayLength(v);
   if (isStaticInteger(ln1)) begin
     Integer ln2 = (ln1 == 0) ? 0 : arrayLength(v[0]);
     if (!isStaticInteger(ln2)) begin
       function any_T mkElem(Integer k);
         return primArraySelect(primArraySelect(v, div(k, ln2)), mod(k, ln2));
       endfunction
       return primArrayGen(ln1 * ln2, mkElem);
     end
     else begin
       Array#(any_T) resv = primArrayNewU(ln1 * ln2);

       for(Integer i = (ln1 - 1); i >= 0; i = i - 1)
         for(Integer j = (ln2 - 1); j >= 0; j = j - 1)
           resv[(i*ln2) + j] = v[i][j];

       return resv;
     end
   end
   else begin
     if (ln1 == 0)
       return primArrayNewU(0);
     else begin
       Integer ln2 = arrayLength(v[0]);
       function any_T mkElem(Integer k);
         return primArraySelect(primArraySelect(v, div(k, ln2)), mod(k, ln2));
       endfunction
       return primArrayGen(ln1 * ln2, mkElem);
     end
   end

endfunction


// [A,B,C] => [A,B,C, _]
function Array#(any_T) growRight(Array#(any_T) v, Integer k);

   Integer ln = arrayLength(v);
   Array#(any_T) vnew = primArrayNewU(k);

   return append(v, vnew);

endfunction


// [A,B,C] => [_, A,B,C]
function Array#(any_T) growLeft(Array#(any_T) v, Integer k);

   Integer ln = arrayLength(v);
   Array#(any_T) vnew = primArrayNewU(k);

   return append(vnew, v);

endfunction


// [A,B,C] => [A,B]
function Array#(any_T) shrinkRight(Array#(any_T) v, Integer k);

   Integer ln = arrayLength(v);
   return takeAt(v, ln - 1, k);

endfunction

// [A,B,C] => [B, C]
function Array#(any_T) shrinkLeft(Array#(any_T) v, Integer k);

   Integer ln = arrayLength(v);
   return takeAt(v, ln - k - 1, 0);

endfunction


// zip function
function Array#(Tuple2#(fst_T, snd_T)) zip(Array#(fst_T) v1, Array#(snd_T) v2);

  Integer ln = arrayLength(v1);
  if (!isStaticInteger(ln)) begin
    function Tuple2#(fst_T, snd_T) mkElem(Integer i);
      return tuple2(primArraySelect(v1, i), primArraySelect(v2, i));
    endfunction
    return primArrayGen(ln, mkElem);
  end
  else begin
    Array#(Tuple2#(fst_T, snd_T)) resv = primArrayNewU(ln);

    for(Integer i = 0; i < ln; i = i + 1)
      resv[i] = tuple2(v1[i], v2[i]);

    return resv;
  end

endfunction

// zip 3
function Array#(Tuple3#(fst_T, snd_T, thd_T)) zip3(Array#(fst_T) v1, Array#(snd_T) v2, Array#(thd_T) v3);

  Integer ln = arrayLength(v1);
  if (!isStaticInteger(ln)) begin
    function Tuple3#(fst_T, snd_T, thd_T) mkElem(Integer i);
      return tuple3(primArraySelect(v1, i), primArraySelect(v2, i), primArraySelect(v3, i));
    endfunction
    return primArrayGen(ln, mkElem);
  end
  else begin
    Array#(Tuple3#(fst_T, snd_T, thd_T)) resv = primArrayNewU(ln);

    for(Integer i = 0; i < ln; i = i + 1)
      resv[i] = tuple3(v1[i], v2[i], v3[i]);

    return resv;
  end

endfunction

// zip 4
function Array#(Tuple4#(fst_T, snd_T, thd_T, fth_T)) zip4(Array#(fst_T) v1, Array#(snd_T) v2, Array#(thd_T) v3, Array#(fth_T) v4);

  Integer ln = arrayLength(v1);
  if (!isStaticInteger(ln)) begin
    function Tuple4#(fst_T, snd_T, thd_T, fth_T) mkElem(Integer i);
      return tuple4(primArraySelect(v1, i), primArraySelect(v2, i), primArraySelect(v3, i), primArraySelect(v4, i));
    endfunction
    return primArrayGen(ln, mkElem);
  end
  else begin
    Array#(Tuple4#(fst_T, snd_T, thd_T, fth_T)) resv = primArrayNewU(ln);

    for(Integer i = 0; i < ln; i = i + 1)
      resv[i] = tuple4(v1[i], v2[i], v3[i], v4[i]);

    return resv;
  end

endfunction

// unzip
function Tuple2#(Array#(fst_T), Array#(snd_T)) unzip(Array#(Tuple2#(fst_T, snd_T)) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln)) begin
    function fst_T mkFst(Integer i);
      return primArraySelect(v, i).fst();
    endfunction
    function snd_T mkSnd(Integer i);
      return primArraySelect(v, i).snd();
    endfunction
    return tuple2(primArrayGen(ln, mkFst), primArrayGen(ln, mkSnd));
  end
  else begin
    Array#(fst_T) res1 = primArrayNewU(ln);
    Array#(snd_T) res2 = primArrayNewU(ln);

    for(Integer i = 0; i < ln; i = i + 1)
    begin
      res1[i] = v[i].fst();
      res2[i] = v[i].snd();
    end

    return tuple2(res1, res2);
  end

endfunction

// zip with
function Array#(res_T) zipWith(function res_T f(fst_T f, snd_T s), Array#(fst_T) v1, Array#(snd_T) v2);

  Integer ln = arrayLength(v1);
  if (!isStaticInteger(ln)) begin
    function res_T mkElem(Integer i);
      return f(primArraySelect(v1, i), primArraySelect(v2, i));
    endfunction
    return primArrayGen(ln, mkElem);
  end
  else begin
    Array#(res_T) resv = primArrayNewU(ln);

    for(Integer i = 0; i < ln; i = i + 1)
      resv[i] = f(v1[i], v2[i]);

    return resv;
  end

endfunction

// zip with 3
function Array#(res_T) zipWith3(function res_T f(fst_T f, snd_T s, thd_T t), Array#(fst_T) v1, Array#(snd_T) v2, Array#(thd_T) v3);

  Integer ln = arrayLength(v1);
  if (!isStaticInteger(ln)) begin
    function res_T mkElem(Integer i);
      return f(primArraySelect(v1, i), primArraySelect(v2, i), primArraySelect(v3, i));
    endfunction
    return primArrayGen(ln, mkElem);
  end
  else begin
    Array#(res_T) resv = primArrayNewU(ln);

    for(Integer i = 0; i < ln; i = i + 1)
      resv[i] = f(v1[i], v2[i], v3[i]);

    return resv;
  end

endfunction

function Array#(any_T) reverse(Array#(any_T) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln)) begin
    function any_T mkElem(Integer i);
      return primArraySelect(v, ln - 1 - i);
    endfunction
    return primArrayGen(ln, mkElem);
  end
  else if (ln <= 1) return v;
  else
  begin
    Array#(any_T) resv = primArrayNewU(ln);

    for(Integer i = 0; i < ln; i = i + 1)
      resv[ln - i - 1] = v[i];

    return resv;
  end

endfunction

function Bool elem(any_T x, Array#(any_T) v)
  provisos
          (Eq#(any_T));

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln)) begin
    function Bool eqX(any_T y);
      return x == y;
    endfunction
    return primArrayAny(map(eqX, v));
  end
  else begin
    Bool res = False;

    for(Integer i = 0; (i < ln) && (res == False); i = i + 1)
      res = x == v[i];

    return res;
  end

endfunction

function Bool any(function Bool f(any_T x), Array#(any_T) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln)) begin
    return primArrayAny(map(f, v));
  end
  else begin
    Bool res = False;

    for(Integer i = 0; (i < ln) && (res == False); i = i + 1)
      res = f(v[i]);

    return res;
  end

endfunction

function Bool all(function Bool f(any_T x), Array#(any_T) v);

  Integer ln = arrayLength(v);
  if (!isStaticInteger(ln)) begin
    return primArrayAll(map(f, v));
  end
  else begin
    Bool res = True;

    for(Integer i = 0; (i < ln) && (res == True); i = i + 1)
      res = f(v[i]);

    return res;
  end

endfunction

endpackage
