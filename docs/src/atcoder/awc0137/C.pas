program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #default #sort
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	n, i, j, t, s, e, x, h, ans: int32;
	a: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, t);

	a := tlist<int32>.create;
	for i := 1 to n do begin
		readln(s, e);
		j := a.add(2*s+1);
		a.exchange(j, random(j+1));
		j := a.add(2*e);
		a.exchange(j, random(j+1));
	end;
	a.sort;

	h := 0;
	ans := 0;
	for x in a do begin
		inc(h, x mod 2 * 2 - 1);
		ans := max(ans, h);
	end;

	writeln(ans);
	a.free;
end.
