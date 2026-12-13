program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	n, m, i, j, k, v, y, ans: int32;
	x: int64;
	a, b: tlist<int32>;
	sa, sb, nob: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, m, k);
	readln(x, y);

	a := tlist<int32>.create;
	for i := 0 to n-1 do begin
		read(v);
		a.add(v);
		a.exchange(i, random(i+1));
	end;
	readln;
	a.sort;

	sa[0] := 0;
	for i := 0 to n-1 do
		sa[i+1] := sa[i] + a[i];

	b := tlist<int32>.create;
	for j := 0 to m-1 do begin
		read(v);
		b.add(v);
		b.exchange(j, random(j+1));
	end;
	readln;
	b.sort;

	sb[0] := 0;
	nob[0] := 0;
	for j := 0 to m-1 do begin
		sb[j+1] := sb[j] + b[j];
		nob[j+1] := nob[j] + (b[j] + k-1) div k;
	end;

	ans := 0;
	i := n;
	j := 0;
	while (j <= m) and (nob[j] <= y) do begin
		while sa[i] > x + int64(y) * k - sb[j] do dec(i);
		ans := max(ans, i+j);
		inc(j);
	end;

	writeln(ans);
	a.free;
	b.free;
end.
