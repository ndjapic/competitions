program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 30;
var
	n, m, x, y, e, ans: int32;
	s: string;
	a: array [1 .. NN] of uint32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	ans := 0;
	for y := 1 to n do begin
		readln(s);

		a[y] := 0;
		for e := 1 to m do
			if s[e] = 'x' then inc(a[y], 1 shl e);

		for x := 1 to y-1 do
			if a[x] and a[y] = 0 then inc(ans);
	end;

	writeln(ans);
end.
