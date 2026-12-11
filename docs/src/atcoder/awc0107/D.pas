program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA #unsolved #bisect
uses
	math;
const
	NN = 200 * 1000;
	PRIME = 1000 * 1000 * 1000 + 7;
var
	n, i, ans: int32;
	k, b, s, l, r, m: int64;
	a: array [1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	r := k+1;
	l := int64(1) shl 61;
	for i := 1 to n do begin
		read(a[i]);
		inc(r, a[i]);
		l := min(l, a[i]);
	end;
	readln;

	while r-l > 1 do begin
		m := (r+l) div 2;

		s := k;
		for i := 1 to n do begin
			b := max(0, m - a[i]);
			dec(s, b);
		end;

		if s >= 0 then
			l := m
		else
			r := m;
	end;

	for i := 1 to n do begin
		b := max(0, l - a[i]);
		dec(k, b);
		inc(a[i], b);
	end;

	i := 1;
	while k > 0 do begin
		if a[i] = l then begin
			dec(k);
			inc(a[i]);
		end;
		inc(i);
	end;

	{writeln(' k=',k);}

	ans := 1;
	for i := 1 to n do
		ans := a[i] mod PRIME * ans mod PRIME;

	writeln(ans);
end.
