program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	Generics.Collections, Math;
const
	NN = 100 * 1000;
var
	n, i, u, v: int32;
	u, v, c: array [1 .. NN] of int32;
	adj: array [1 .. NN] of TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for u := 1 to n do adj[u] := TList<int32>.Create;
	try

		for i := 1 to m do begin
			readln(u[i], v[i], c[i]);
			adj[u[i]].add(i);
		end;

	finally
		for u := 1 to n do adj[u] := TList<int32>.Create;
	end;
end.
