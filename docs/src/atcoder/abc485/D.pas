program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 300 * 1000;
var
	n, i, j, i2, j2: int32;
	ans: int64;
	s: string;
	a, b, c: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);

	a[0] := 0;
	b[0] := 0;
	c[0] := 0;

	for i := 1 to n do begin
		a[i] := a[i-1];
		b[i] := b[i-1];
		c[i] := c[i-1];
		case s[i] of
			'A': inc(a[i]);
			'B': inc(b[i]);
			'C': inc(c[i]);
		end;
	end;

	ans := 0;
	if (a[n] >= 3) and (b[n] >= 3) and (c[n] >= 3) then begin

		j2 := n;
		while (j2 > 0) and ((a[n] = a[j2]) or (b[n] = b[j2]) or (c[n] = c[j2])) do
			dec(j2);

		i2 := j2;
		while (i2 > 0) and ((a[i2] = a[j2]) or (b[i2] = b[j2]) or (c[i2] = c[j2])) do
			dec(i2);

		j := 0;
		for i := 1 to i2 do
			if (a[i] > 0) and (b[i] > 0) and (c[i] > 0) then begin
				j := max(j, i);
				while (j <= j2) and ((a[j] <= a[i]) or (b[j] <= b[i]) or (c[j] <= c[i])) do
					inc(j);
				if j <= j2 then inc(ans, j2-j+1);
			end;

	end;

	writeln(ans);
end.
