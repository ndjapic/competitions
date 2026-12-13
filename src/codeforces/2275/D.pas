program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved #binary #search
uses
	math;
const
	NN = 200 * 1000;
var
	notc, tci, n, i: int32;
	k, need, l, r, m: int64;
	a, b, c, s, d: array [1 .. NN] of int64;
	adjustable: array [1 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, k);

		l := int64(1) shl 60;
		r := l + 1;
		for i := 1 to n do begin
			readln(a[i], b[i], c[i]);
			s[i] := a[i] + b[i] + c[i];
			l := min(l, s[i]);
			adjustable[i] := (a[i] > b[i]) or (a[i] > c[i]) or (b[i] > c[i]);
			if not adjustable[i] then begin
				r := min(r, s[i] + 1);
				d[i] := int64(1) shl 60;
				if (a[i] < b[i]) and (c[i] >= b[i]) then
					d[i] := min(d[i], c[i] - b[i] + 1);
				if (a[i] < c[i]) and (b[i] >= c[i]) then
					d[i] := min(d[i], b[i] - c[i] + 1);
			end;
		end;

		while r-l > 1 do begin
			m := (r+l) div 2;

			i := 1;
			need := 0;
			while (i <= n) and (need <= k) do begin
				if m > s[i] then begin
					if adjustable[i] then
						inc(need, m - s[i])
					else
						inc(need, 2 * d[i] + m - s[i]);
				end;
				inc(i);
			end;

			if need > k then
				r := m
			else
				l := m;
		end;

		writeln(l);

	end;
end.
