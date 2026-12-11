program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections,
	generics.defaults;
var
	n, k, i, x, ans: int32;
	a: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, k);

	a := tlist<int32>.create;
	for i := 1 to n do begin
		read(x);
		a.add(x);
		a.exchange(i-1, random(i));
	end;
	readln;
	a.sort;

	ans := 0;
	for i := 0 to n-1 do
		if a[i] >= a[n-k] then inc(ans);

	writeln(ans);
	a.free;
end.
