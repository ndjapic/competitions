program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, m, i, u, v, a, b, c, ans: int32;
	adj: array [1 .. NN, 1 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, m);

	for u := 1 to n do
		for v := 1 to n do adj[u, v] := false;

	for i := 1 to m do begin
		readln(u, v);
		adj[u, v] := true;
		adj[v, u] := true;
	end;

	ans := 0;
	for c := 3 to n do
		for b := 2 to c-1 do
			if adj[b, c] then
				for a := 1 to b-1 do
					if adj[a, b] and adj[a, c] then inc(ans);

	writeln(ans);
end.
