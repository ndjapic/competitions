program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000 + 1;
var
	n, i, d: int32;
	ans: int64;
	s: string;
	a: array [0 .. NN] of int8;
	c: array [0 .. 2] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);

	for i := 1 to n do
		case s[i] of
			'R': a[i] := 0;
			'G': a[i] := 1;
			'B': a[i] := 2;
		end;

	a[0] := (a[1] + 2) mod 3;
	a[n+1] := (a[n] + 2) mod 3;
	for d := 0 to 2 do c[d] := 0;

	ans := 0;
	for i := 0 to n do begin
		d := (a[i+1] - a[i] + 3) mod 3;
		inc(ans, c[(d+2) mod 3]);
		inc(c[d]);
	end;

	writeln(ans);
end.
