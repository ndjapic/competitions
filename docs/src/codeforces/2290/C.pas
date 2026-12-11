program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults;
const
	NN = 200 * 1000;
var
	notc, tci, n, i, x, l, r, k: int32;
	h: tlist<int32>;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;
	h := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		h.clear;
		for i := 1 to n do begin
			read(x);
			h.add(x);
			h.exchange(i-1, random(i));
		end;
		readln;
		h.sort;

		l := 1;
		r := n;
		for i := 0 to n-1 do
			if odd(i) then begin
				a[r] := h[i];
				dec(r);
			end else begin
				a[l] := h[i];
				inc(l);
			end;

		k := 0;
		for i := 1 to n do
			if (i = 1) or (a[i-1] < a[i]) then
				inc(k)
			else if (i = n) or (a[i] > a[i+1]) then
				inc(k);

		writeln(k);
		for i := 1 to n-1 do write(a[i], ' ');
		writeln(a[n]);

	end;
end.
