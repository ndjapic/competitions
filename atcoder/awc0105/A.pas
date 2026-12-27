program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100 * 1000;
var
	n, q, i, j: int32;
	ans: int64;
	s: string;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);

	for i := 1 to n do read(a[i]);
	readln;

	readln(s);
	ans := 0;
	i := 1;
	for j := 1 to q do begin
		case s[j] of
			'R': i := i mod n + 1;
			'L': i := (i+n-2) mod n + 1;
		end;
		inc(ans, a[i]);
	end;

	writeln(ans);
end.
