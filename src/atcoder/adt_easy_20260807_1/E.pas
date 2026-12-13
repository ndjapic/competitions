program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved #default #sort
uses
	generics.collections, generics.defaults, math;
const
	NN = 300 * 1000;
var
	n, i, x, ans: int32;
	a: tlist<int32>;
	s: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);

	ans := 1;
	for i := 1 to n do begin
		read(x);
		a.add(x);
		a.exchange(i-1, random(i));
	end;
	readln;
	a.sort;

	s[0] := 0;
	for i := 0 to n-1 do s[i+1] := s[i] + a[i];

	l := 0;
	r := n-1;
	while l < r do
		if a[l] + a[r] < 1e8 then
			inc(l)
		else
			dec(r);

	writeln(min(ans, n));
	a.free;
end.
