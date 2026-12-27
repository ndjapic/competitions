program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #default #sort
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	n, i, k, t, x, ans: int32;
	a: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, k, t);
	a := tlist<int32>.create;

	for i := 0 to n-1 do begin
		read(x);
		if x <= t then begin
			a.add(x);
			a.exchange(a.count - 1, random(a.count));
		end;
	end;
	readln;

	a.add(t);
	a.sort;
	n := a.count;
	x := 0;
	ans := 0;

	for i := 0 to n-1 do begin
		if x < a[i] + k then
			inc(ans, (a[i] - x + k-1) div k);
		x := a[i] + k;
	end;

	writeln(ans);
	a.free;
end.
