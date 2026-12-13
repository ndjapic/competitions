program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	math;
const
	NN = 200 * 1000;
	INF = 1 shl 30;
var
	n, i, x, y: int32;
	ans: int64;
	p, dsu, size: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function find(v: int32): int32;
begin
	if dsu[dsu[v]] <> dsu[v] then dsu[v] := find(dsu[v]);
	find := dsu[v];
end;

procedure union2(u, v: int32);
begin
	dsu[v] := u;
	inc(size[u], size[v]);
end;

procedure union1(u, v: int32);
begin
	u := find(u);
	v := find(v);
	if u = v then
	else if size[u] > size[v] then
		union2(u, v)
	else
		union2(v, u);
end;

procedure find_dist(i: int32);
begin
	if dist[i] = INF then begin
		dist := 1 + find_dist(p[i]);
		parent[i] := parent[p[i]];
	end else
		parent[i] := i;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do begin
		dist[i] := INF;
		read(p[i]);
		seen[i] := false;
	end;
	readln;

	for i := 1 to n do dfs(i);

	writeln(ans);
end.
