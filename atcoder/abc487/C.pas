program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, Math;
const
	NN = 500;
	INF = 1 shl 30;
type
	TPath = record
		i, j, d: int32;
	end;
var
	n, i, j, r, c: int32;
	p: TPath;
	bfs: TQueue<TPath>;
	a: array [1 .. NN, 1 .. NN] of int32;
	dp: array [1 .. NN, 1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do begin
		for j := 1 to n do begin
			read(a[i, j]);
			dp[i, j] := INF;
		end;
		readln;
	end;

	p.i := 1;
	p.j := 1;
	p.d := 1;
	dp[1, 1] := 1;
	bfs := TQueue<TPath>.Create;
	bfs.Enqueue(p);

	while bfs.Count > 0 do begin

		p := bfs.Dequeue;
		i := p.i;
		j := p.j;

		if dp[i, j] = p.d then begin
			inc(p.d);
			for r := max(1, i-1) to min(n, i+1) do
				for c := max(1, j-1) to min(n, j+1) do
					if abs(r-i) + abs(c-j) = 1 then begin
						p.i := r;
						p.j := c;

						if odd(r+c) and (a[r, c] >= a[i, j]) then
						else if not odd(r+c) and (a[r, c] <= a[i, j]) then
						else if dp[r, c] > p.d then begin
							dp[r, c] := p.d;
							bfs.Enqueue(p);
						end;
					end;
		end;
	end;

	if dp[n, n] >= INF then dp[n, n] := -1;
	writeln(dp[n, n]);
	bfs.Free;
end.
