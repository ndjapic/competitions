program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, m, i, a, b, ans: int32;
	seen: array [1 .. NN, 1 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for a := 2 to n do
		for b := 1 to a-1 do seen[a, b] := false;

	for i := 1 to m do begin
		readln(a, b);
		if a > b then
			seen[a, b] := true
		else
			seen[b, a] := true;
	end;

	ans := 0;
	for a := 2 to n do
		for b := 1 to a-1 do
			if seen[a, b] then inc(ans);

	writeln(ans);
end.
