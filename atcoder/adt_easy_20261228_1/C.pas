program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, Generics.Defaults;
const
	NN = 100;
var
	n, i, x, grade, l, r, m: int32;
	a: array [1 .. NN] of int32;
	b: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, x);

	grade := 0;
	for i := 1 to n-1 do begin
		read(a[i]);
		inc(grade, a[i]);
	end;
	readln;

	l := -1;
	r := NN+1;
	b := tlist<int32>.create;

	while r-l > 1 do begin
		m := (r+l) div 2;
		b.clear;
		for i := 1 to n-1 do b.add(a[i]);
		b.add(m);
		b.sort;

		if grade + m - b[0] - b[n-1] >= x then
			r := m
		else
			l := m;
	end;

	b.free;
	if r > NN then r := -1;
	writeln(r);
end.
