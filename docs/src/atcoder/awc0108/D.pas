program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections,
	generics.defaults, math;
const
	NN = 100 * 1000;
var
	n, m, i, j, u, v: int32;
	adj: array [1 .. NN] of tlist<int32>;
	tar, k, c, t: array [1 .. NN] of int32;
	id: array [1 .. NN] of boolean;
	p: array [1 .. NN] of int8;
	per: tlist<int8>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int8): int32;
begin
	result := CompareValue(t[l], t[r]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);
	per := tlist<int8>.create;

	for i := 1 to n do begin
		read(t[i]);
		per.add(i);
		per.exchange(i-1, random(i));
	end;
	readln;
	per.sort(TComparer<int8>.construct(cmp));

	writeln(p[0], ' ', p[1], ' ', p[2]);

	per.free;
end.
