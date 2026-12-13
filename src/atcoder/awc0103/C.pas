program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA #unsolved
uses
	generics.collections,
	generics.defaults;
const
	NN = 1000 * 1000;
var
	n, i, x, d, l, r: int32;
	ans: int64;
	a: array [1 .. NN] of int32;
	b: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);

	b := tlist<int32>.create;
	for i := 0 to n-1 do begin
		read(x);
		b.add(x);
		b.exchange(i, random(i+1));
	end;
	b.sort;

	i := (n+1) div 2;
	a[i] := b[0];
	l := 1;
	r := n-1;

	d := 1;
	while l <= r do begin
		if odd(d) then begin

			a[i+d] := b[r];
			dec(r);
			if l <= r then begin
				a[i-d] := b[r];
				dec(r);
			end;

		end else begin

			a[i+d] := b[l];
			inc(l);
			if l <= r then begin
				a[i-d] := b[l];
				inc(l);
			end;

		end;
		inc(d);
	end;

	ans := 0;
	for i := 2 to n do
		inc(ans, abs(a[i] - a[i-1]));

	writeln(ans);
	b.free;
end.
