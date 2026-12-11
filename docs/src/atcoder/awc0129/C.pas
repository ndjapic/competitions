program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #default #sort #bisect
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	n, i, x, m, j, l, r: int32;
	ans: int64;
	d: tlist<int32>;
	bonus: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function BisectRight(x: int32): int32;
var
	l, r, m: int32;
begin
	l := -1;
	r := n;
	while r-l > 1 do begin
		m := (r+l) div 2;
		if x < d[m] then
			r := m
		else
			l := m;
	end;
	result := r;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, m);

	d := tlist<int32>.create;
	for i := 1 to n do begin
		read(x);
		d.add(x);
		d.exchange(i-1, random(i));
		bonus[i-1] := 0;
	end;
	readln;
	d.sort;

	for j := 1 to m do begin
		readln(l, r);
		i := BisectRight(l-1);
		inc(bonus[i]);
		i := BisectRight(r);
		dec(bonus[i]);
	end;

	ans := 0;
	for i := 0 to n-1 do begin
		inc(ans, d[i]);
		if bonus[i] > 0 then inc(ans, d[i]);
		inc(bonus[i+1], bonus[i]);
	end;
	d.free;

	writeln(ans);
end.
