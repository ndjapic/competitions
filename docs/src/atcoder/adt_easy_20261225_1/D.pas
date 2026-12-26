program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	MM = 100;
var
	n, m, i, j, l, x: int32;
	water: boolean;
	seen: array [1 .. MM] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for j := 1 to m do seen[j] := false;

	for i := 1 to n do begin
		readln(l);
		water := true;
		for j := 1 to l do begin
			read(x);
			if water and not seen[x] then begin
				water := false;
				seen[x] := true;
				writeln(x);
			end;
		end;
		readln;
		if water then writeln(0);
	end;
end.
