program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, Generics.Defaults, Math;
const
	NN = 200 * 1000;
type
	TEdge = record
		u, v, c: int32;
	end;
var
	ntc, tci, n, m, i, l, r, v: int32;
	ans: int64;
	e: TEdge;
	edges: TList<TEdge>;
	dp, dp2: array [1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function CompareEdges(constref l, r: TEdge): int32;
begin
	Result := CompareValue(l.c, r.c);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;
	edges := TList<TEdge>.Create;
	try

		readln(ntc);
		for tci := 1 to ntc do begin

			readln(n, m);

			for i := 1 to m do begin
				readln(e.u, e.v, e.c);
				edges.add(e);
				edges.Exchange(i-1, random(i));
			end;
			edges.Sort(TComparer<TEdge>.Construct(CompareEdges));

			for v := 1 to n do dp[v] := 0;

			r := m-1;
			for l := m-1 downto 0 do
				if (l = 0) or (edges[l-1].c < edges[l].c) then begin

					for i := l to r do begin
						e := edges[i];
						dp2[e.u] := 0;
						dp2[e.v] := 0;
					end;

					for i := l to r do begin
						e := edges[i];
						dp2[e.u] := max(dp2[e.u], e.c + dp[e.v]);
						dp2[e.v] := max(dp2[e.v], e.c + dp[e.u]);
					end;

					for i := l to r do begin
						e := edges[i];
						dp[e.u] := max(dp[e.u], dp2[e.u]);
						dp[e.v] := max(dp[e.v], dp2[e.v]);
					end;

					r := l-1;
				end;

			ans := 0;
			for v := 1 to n do ans := max(ans, dp[v]);
			writeln(ans);
			edges.Clear;

		end;

	finally
		edges.Free;
	end;
end.
