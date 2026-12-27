program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #default #sort
uses
	generics.collections,
	generics.defaults;
var
	n, m, i, k, x: int32;
	ans: int64;
	a: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, m, k);

	a := tlist<int32>.create;
	for i := 1 to n+m do begin
		readln(x);
		a.add(x);
		a.exchange(i-1, random(i));
	end;
	a.sort;

	ans := 0;
	for i := n+m-k to n+m-1 do inc(ans, a[i]);
	writeln(ans);
	a.free;
end.
