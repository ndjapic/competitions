program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	N = 9;
var
	k, i, a: int32;
	seen: array [1 .. N] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(k);

	for a := 1 to N do seen[a] := false;

	for i := 1 to k do begin
		read(a);
		seen[a] := true;
	end;
	readln;

	a := 1;
	while (a <= N) and not seen[a] do inc(a);

	if not seen[N] then a := -1;
	writeln(a);
end.
