program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #graph #bfs #queue #set #pathfinder91
uses
	generics.collections, math;
const
	NN = 200 * 1000;
type
	tnode = record
		i, d: int32;
	end;
var
	n, m, k, q, t, i, j, x, p, d, ans: int32;
	u, v, s: array [1 .. NN] of int32;
	adj: array [1 .. NN] of tlist<int32>;
	fire: tdictionary<int32, boolean>;
	dist: array [1 .. NN] of int32;
	bfs: tqueue<tnode>;
	node: tnode;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, k, q, t);

	for j := 1 to m do readln(u[j], v[j]);

	for i := 1 to k do read(s[i]);
	readln;

	fire := tdictionary<int32, boolean>.create;
	for i := 1 to q do begin
		read(p);
		fire.AddOrSetValue(p, true);
	end;

	for i := 1 to n do adj[i] := tlist<int32>.create;

	for j := 1 to m do
		if not fire.ContainsKey(u[j]) and not fire.ContainsKey(v[j]) then begin
			adj[u[j]].add(v[j]);
			adj[v[j]].add(u[j]);
		end;

	for i := 1 to n do dist[i] := n;
	dist[t] := 0;
	bfs := tqueue<tnode>.create;
	node.i := t;
	node.d := 0;
	bfs.enqueue(node);

	while bfs.count > 0 do begin
		node := bfs.dequeue;
		i := node.i;
		d := node.d;

		if d = dist[i] then begin
			inc(d);
			node.d := d;

			for x in adj[i] do
				if dist[x] > d then begin
					dist[x] := d;
					node.i := x;
					bfs.enqueue(node);
				end;
		end;
	end;

	ans := 0;
	for i := 1 to k do
		ans := max(ans, dist[s[i]]);

	if ans = n then ans := -1;
	writeln(ans);

	fire.free;
	for i := 1 to n do adj[i].free;
	bfs.free;
end.
