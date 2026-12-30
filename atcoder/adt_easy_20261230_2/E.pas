program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 2001;
var
	n, t, a: int32;
	seen: array [0 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for t := 1 to 2*n+1 do seen[t] := false;

	t := 1;
	while t <= 2*n+1 do
		if seen[t] then
			inc(t)
		else begin
			writeln(t);
			seen[t] := true;
			flush(output);
			readln(a);
			seen[a] := true;
		end;
end.
