program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #graph #dfs #optimize #tour
uses
	Generics.Collections, Generics.Defaults, Math;
const
	NN = 10;
type
	TEdge = record
		v: int8;
		c: int32;
	end;
var
	n, m, i, u, v: int8;
	ans: int32;
	e: TEdge;
	adj: array [1 .. NN] of TList<TEdge>;
	seen: array [1 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

procedure dfs(u: int8; c: int32);
var
	e: TEdge;
begin
	if not seen[u] then begin
		seen[u] := true;
		ans := max(ans, c);
		for e in adj[u] do
			dfs(e.v, c + e.c);
		seen[u] := false;
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for v := 1 to n do begin
		adj[v] := TList<TEdge>.Create;
		seen[v] := false;
	end;

	for i := 1 to m do begin
		readln(u, v, e.c);
		e.v := v;
		adj[u].Add(e);
		e.v := u;
		adj[v].Add(e);
	end;

	ans := 0;
	for v := 1 to n do dfs(v, 0);
	writeln(ans);

	for v := 1 to n do adj[v].Free;
end.
