program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, m, i, j, x, y: int32;
	space: boolean;
	plays: array [1 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for x := 1 to NN do plays[x] := false;

	for i := 1 to n do begin
		read(x);
		plays[x] := true;
	end;
	readln;

	for j := 1 to m do begin
		readln(x, y);
		plays[x] := false;
		plays[y] := true;
	end;

	space := false;
	for x := 1 to NN do
		if plays[x] then begin
			if space then
				write(' ')
			else
				space := true;

			write(x);
		end;

	writeln;
end.
