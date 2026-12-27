program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #default #sort
uses
	generics.collections, generics.defaults, math;
const
	NN = 360;
var
	n, i, ans: int32;
	a: array [1 .. NN] of int32;
	s: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);

	for i := 1 to n do read(a[i]);
	readln;

	s := tlist<int32>.create;
	s.add(0);
	for i := 0 to n-1 do begin
		s.add((s[i] + a[n-i]) mod NN);
		s.exchange(i, random(i+1));
	end;
	s.add(NN);
	s.sort;

	ans := 0;
	for i := 0 to n do
		ans := max(ans, s[i+1] - s[i]);

	writeln(ans);
	s.free;
end.
