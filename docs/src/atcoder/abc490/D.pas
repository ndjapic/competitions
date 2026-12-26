program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #pathfinder01 #queue
uses
	Generics.Collections, Math;
const
	NN = 5000;
	CC = 8;
	INF = NN;
var
	n, m, x, y, i, u, v, c, mask, ans: int32;
	p: array [1 .. CC] of int32;
	adj: array [1 .. NN, 1 .. CC] of tlist<int32>;
	dist: array [1 .. NN] of int32;
	q: TQueue<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, y);

	for c := 1 to CC do begin
		read(p[c]);
		for u := 1 to n do adj[u, c] := tlist<int32>.create;
	end;
	readln;

	for i := 1 to m do begin
		readln(u, v, c);
		adj[u, c].add(v);
		adj[v, c].add(u);
	end;

	ans := INF;
	q := TQueue<int32>.Create;
	for mask := 255 downto 0 do begin
		x := 0;
		for c := 1 to 8 do
			if odd(mask shr (c-1)) then inc(x, p[c]);

		if x <= y then begin
			q.Clear;
			q.Enqueue(1);
			for u := 2 to n do dist[u] := INF;
			dist[1] := 0;

			while q.Count > 0 do begin
				u := q.Dequeue;
				for c := 1 to CC do
					if odd(mask shr (c-1)) then
						for v in adj[u, c] do
							if dist[v] > dist[u] + 1 then begin
								dist[v] := dist[u] + 1;
								q.Enqueue(v);
							end;
			end;

			ans := min(ans, dist[n]);
		end;
	end;
	q.Free;

	if ans = INF then ans := -1;
	writeln(ans);

	for c := 1 to 8 do
		for u := 1 to n do adj[u, c].free;
end.
