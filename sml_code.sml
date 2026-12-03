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

(*Lists*)

[1,2,3];
[true,false, true];
[[1,2,3],[4,5],[6]];
[];
nil;

(*head and tail*)

hd[1,2,3];
hd[[1,2],[3]];
hd[[1],[6,5]];

tl[1,2,3];
tl[[1,2],[3]];
tl[[1],[6,5]];

(*read cons*)
(*element into group*)

5::[];
1::[2,3];
[1,2]::[[3],[4,5,6,7]];

(*append*)
(*group with group*)

[5] @ [];
[1] @ [2,3];
[[1,2]] @ [[3],[4,5,6,7]];

(*Comparing lists for equality*)

[1,2,3]=[1,2,3];
[1,2]=[2,1];
tl[1] = [];

(*concat Function (1 and 2)*)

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

(*length Function*)

fun length(L) = 
if L=[]
then 0
else 1 + length(tl(L));

length([1,4,5]);
length([]);
length([(2,4), (3,6)]);

(*doubleall Function*)

fun doubleall(L) =
if L=[] 
then []
else (2*hd(L))::doubleall(tl(L));

doubleall[1,3,5,7];
doubleall[2,4,1999,9];
doubleall[500, 300, 43];

(*reverse Function*)

fun reverse(L) =
if L = []
then []
else reverse(tl(L)) @ [hd(L)];

reverse[1,2];
reverse[2,3];
reverse[(2,5), (5,4), (3, 4)];

(*Equality Operators*)

(1,2) = (2,3);
[1, 2] = [1, 2, 3];
[1, 2] <> [1, 2, 3];

(* filter_even - function that keeps only the even numbers in a list *)

fun filter_even(L) = 
if L = []
then []
else
  if hd(L) mod 2 = 0
  then hd(L)::filter_even(tl(L))
  else filter_even(tl(L));

filter_even([1,5,8]);
filter_even([2,4,6,8,7]);
filter_even([1, 5, 9, 11]);

(* sum_list - function that sums the elements of a list *)

fun sum_list(L) = 
if L = []
then 0
else hd(L) + sum_list(tl(L));

sum_list([1,2,3,4]);
sum_list([600, 66]);
sum_list([9000,100000, 590000000, 20, 4]);

(*Pattern Matching*)

(*fact Function*)

fun fact(0) = 1
  | fact(n) = n * fact(n-1);

fact(6);
fact(0);
fact(12);

(*length2 Function*)

fun length2([]) = 0
  | length2(h::t) = 1 + length2(t);

length2([1,4,5]);
length2([]);
length2([(2,4), (3,6)]);

(*concat 3+4 Function*)

fun concat3([],L) = []
  | concat3(h::t, L) = h::concat(t, L);

concat3([3,5],[6,7]);
concat3([true,true],[false]);
concat3([],[]);

fun concat4([],L) = []
  | concat4(h::t,L) = [h] @ concat(t, L);

concat4([3,5],[6,7]);
concat4([true,true],[false]);
concat4([],[]);

(*reverse2 Function*)

fun reverse2([]) = []
| reverse2(x::L) = reverse2(L) @ [x];

reverse2[2,3];
reverse2[(2,5), (5,4), (3, 4)];
reverse2[2.4,2.1,64.1];

(*apply Function*)

fun apply(f,L) =
if (L=[]) then []
else f(hd(L))::(apply(f,tl(L)));

fun square(x) = (x:int)*x;

apply(square,[2,3,4]);
apply(square,[59]);
apply(double,[1,3,5,7]);

(*exp Functions*)
fun exp(x,0) = 1
  | exp(x,y) = x * exp(x,y-1);

exp(5,2);
exp(0,0);
exp(3,4);

fun exp1 x 0 = 1
  | exp1 x y = x * exp1 x (y-1);

exp1 5 2;
exp1 0 0;
exp1 3 4;

(*datatypes*)

datatype Nat = Zero | Suc of Nat;

fun plus n Zero = n
| plus n (Suc(p)) = Suc(plus n p);

plus (Suc(Zero)) (Suc(Zero));
plus (Zero) (Zero);
plus (Suc(Zero)) (Zero);

fun times n Zero = Zero
| times n (Suc(p)) = plus (times n p) n ;

times (Suc(Zero)) (Suc(Zero));
times ((Zero)) (Suc(Zero));
times (Suc(Zero)) (Zero);

fun natint Zero = 0
| natint (Suc(n)) = natint(n) + 1;

natint(Suc(Suc(Suc(Zero))));
natint(Suc(Suc(Zero)));
natint((Zero));

fun intnat 0 = Zero
| intnat n = Suc(intnat(n-1));

intnat(3);
intnat(2);
intnat(0);

(*Binary Trees*)

datatype 'a BinaryTree = btempty | bt of 'a * 'a BinaryTree * 'a BinaryTree ;

(** empty tree **)
btempty;

val t1 = bt(1,btempty,btempty);

val t2 = bt(2, bt(3, btempty, btempty), bt(4, btempty, btempty));

val t3 = bt(btempty, btempty, btempty);

(*lookup Function*)

fun lookup (btempty, _) = false
 | lookup(bt(root:int,left,right),x:int) =
 if (x = root) then true
 else (if (x <= root) then lookup(left,x)
 else lookup(right,x) );

lookup(t1,6);
lookup(t2,4);
lookup(btempty,1);

(*Tree Traversal*)

fun inorder (btempty) = []
| inorder(bt(root:'a,left,right)) =
inorder(left) @ (root :: inorder(right));

fun preorder (btempty) = []
| preorder(bt(root:'a,left,right)) =
root :: (preorder(left) @ preorder(right));

fun postorder (btempty) = []
| postorder(bt(root:'a,left,right)) =
(postorder(left) @ postorder(right)) @ (root ::
[]);

(*Expression Samples*)

val Expression =
 bt("+",
 bt("*",
 bt("+",
 bt("2",btempty,btempty),
 bt("5",btempty,btempty) ),
 bt("*",
 bt("3",btempty,btempty),
 bt("4",btempty,btempty) ) ),
 bt("*",
 bt("1",btempty,btempty),
 bt("6",btempty,btempty) ) );

inorder(Expression);
preorder(Expression);
postorder(Expression);

(* Binary tree processing *)

fun left_subtree btempty = btempty
| left_subtree(bt(_,left,_)) = left;

fun right_subtree btempty = btempty
| right_subtree(bt(_,_,right)) = right;

exception label_has_nil_argument;

fun label btempty = raise label_has_nil_argument
| label(bt(value,_,_)) = value;

(* Sample binary trees *)
val Tree = bt(2,btempty,
bt(3,btempty,
bt(7,bt(6,bt(5,btempty,btempty),
btempty),
bt(8,btempty,btempty))
)
);
val Tree1 = bt(3,btempty,btempty);
val Tree2 = bt(5,bt(1,btempty,btempty),btempty);
val Tree3 = bt(7,bt(4,btempty,btempty),
bt(12,btempty,btempty));
val Tree4 = bt("*",
bt("/",
bt("-",bt("7",btempty,btempty),
bt("a",btempty,btempty) ),
bt("5",btempty,btempty) ),
bt("exp",
bt("+",bt("a",btempty,btempty),
bt("b",btempty,btempty) ),
bt("3",btempty,btempty) ));
val Expression = bt("+",
bt("*",
bt("+",
bt("2",btempty,btempty),
bt("5",btempty,btempty) ),
bt("*",
bt("3",btempty,btempty),
bt("4",btempty,btempty) ) ),
bt("*",
bt("1",btempty,btempty),
bt("6",btempty,btempty) ) );
lookup(Tree,6);
lookup(Tree,1);
lookup(Tree,8);
lookup(Tree,9);
lookup(btempty,6);
inorder(Tree);
preorder(Tree);
postorder(Tree);
inorder(Expression);
preorder(Expression);
postorder(Expression);

(*sum Function Pattern Matching*)
fun sum([]) = 0 | sum(h::t) = h + sum(t);

sum([1,2,3,4]);
sum([600, 66]);
sum([9000,100000, 590000000, 20, 4]);

(*map Function*)
fun f(x) = if x = 0 then 1 else 5;

map f [1,2,4];
map f[4,0,8];
map f[0,0,0];





