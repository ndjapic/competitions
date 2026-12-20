program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults, math;
var
	n, q, i, l, r, s, e: int32;
	al, ar: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function bisect(a: tlist<int32>; x: int32): int32;
var
	l, r, m: int32;
begin
	l := -1;
	r := n;
	while r-l > 1 do begin
		m := (r+l) div 2;
		if a[m] <= x then
			l := m
		else
			r := m;
	end;
	result := r;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, q);

	al := tlist<int32>.create;
	ar := tlist<int32>.create;

	for i := 0 to n-1 do begin
		readln(l, r);
		al.add(l);
		ar.add(r);
		al.exchange(i, random(i+1));
		ar.exchange(i, random(i+1));
	end;
	al.sort;
	ar.sort;

	for i := 1 to q do begin
		readln(s, e);
		writeln(bisect(ar, s) + n - bisect(al, e-1));
	end;

	al.free;
	ar.free;
end.
