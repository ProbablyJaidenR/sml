open Math;

(*First Examples*)

3;

3+2;

sqrt(2.0);

(*boolean, andalso, orelse*)

not(true);
true andalso false;
true orelse false;

(*Binding Names*)

val three = 3;
three = 3;

val five = 3+2;
three + five;

(*double Function*)

fun double(x) = 2*x;

double(2);
double(222);
double(333333);

(*max Function*)

fun max(x:int,y:int,z:int) =
if ((x>y) andalso (x>z)) then x
else (if (y>z) then y else z);

max(2,3,4);
max(3,2,2);
max(1000000000,0,1);

(*factorial Function*)

fun factorial(x) = if x=0 then 1
else x*factorial(x-1);

factorial(5);
factorial(10);
(*The limit on the online compiler*)
factorial(12);

(*greatest common divisor (gcd) Function*)

fun gcd(m,n):int = if m=n then n
else if m>n then gcd(m-n,n)
else gcd(m,n-m);

gcd(12,30);
gcd(1,20);
gcd(126,2357);

(*Tuple*)
(*Can be different types*)
val t1 = (1,2,3);
val t2 = (4,(5.0,6));
val t3 = (7,8.0,"nine");


fun concat(x,y) =
if x=[]
then y
else hd(x)::concat(tl(x),y);

concat([3,5],[6,7]);
concat([true,true],[false]);
concat([],[]);

fun concat2(x,y) =
if y=[]
then x
else x @ [hd(y)] @ concat([], tl(y));

concat2([3,5],[6,7]);
concat2([true,true],[false]);
concat2([],[]);

fun length(L) = 
if L=[]
then 0
else 1 + length(tl(L));

fun doubleall(L) =
if L=[] 
then []
else (2*hd(L))::doubleall(tl(L));

fun reverse(L) =
if L = []
then []
else reverse(tl(L) @ [hd(L)]);


(* filter_even - function that keeps only the even numbers in a list *)

(* sum_list - function that sums the elements of a list *)


fun sum_list(L) = 
if L = []
then 0
else hd(L) + sum_list(tl(L));

sum_list([1,2,3,4]);


(*list to int*)

fun filter_even(L) = 
if L = []
then []
else
  if hd(L) mod 2 = 0
  then hd(L)::filter_even(tl(L))
  else filter_even(tl(L));

filter_even([1,5,8]);


fun fact(0) = 1
  | fact(n) = n * fact(n-1);


fun length2([]) = 0
  | length2(h::t) = 1 + length2(t);

length2([1,2,3,4]);

fun concat3([],L) = []
  | concat3(h::t, L) = h::concat(t, L);

fun concat4([],L) = []
  | concat4(h::t,L) = [h] @ concat(t, L);

fun f(n) = if n = true then 0 else 1;

fun sum([]) = 0 | sum(h::t) = h + sum(t);

fun f(x) = if x = 0 then 1 else 5;

map f [1,2,4];

datatype 'a BinaryTree = btempty | bt of 'a * 'a BinaryTree * 'a BinaryTree ;

(** empty tree **)
btempty;

val t1 = bt(1,btempty,btempty);

val t2 = bt(2, bt(3, btempty, btempty), bt(4, btempty, btempty));