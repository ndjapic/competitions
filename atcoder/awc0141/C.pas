program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #grid #dp2d
uses
	math;
const
	NN = 2000;
var
	n, m, i, j: int32;
	ans: int64;
	g: array [1 .. NN, 1 .. NN] of int32;
	dpl, dpm, dpr: array [1 .. NN, 1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do begin
		for j := 1 to m do read(g[i, j]);
		readln;
	end;

	for j := 1 to m do begin
		dpl[1, j] := g[1, j];
		dpm[1, j] := g[1, j];
		dpr[1, j] := g[1, j];
	end;

	for i := 2 to n do
		for j := 1 to m do begin
			dpm[i, j] := dpm[i-1, j];

			if j < m then begin
				dpm[i, j] := max(dpm[i, j], dpl[i-1, j]);
				dpl[i, j] := max(dpm[i-1, j+1], dpr[i-1, j+1]) + g[i, j];
			end;

			if j > 1 then begin
				dpm[i, j] := max(dpm[i, j], dpr[i-1, j]);
				dpr[i, j] := max(dpm[i-1, j-1], dpl[i-1, j-1]) + g[i, j];
			end;

			inc(dpm[i, j], g[i, j]);
		end;

	ans := dpm[n, 1];
	for j := 1 to m do begin
		ans := max(ans, dpl[i, j]);
		ans := max(ans, dpm[i, j]);
		ans := max(ans, dpr[i, j]);
	end;

	writeln(ans);
end.
