program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 1000;
var
	n, m, i, j, i1, i2, j1, j2: int32;
	s: string;
	row, col: array [1 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do row[i] := false;
	for j := 1 to m do col[j] := false;

	for i := 1 to n do begin
		readln(s);
		for j := 1 to m do
			if s[j] = '#' then begin
				row[i] := true;
				col[j] := true;
			end;
	end;

	i1 := 1;
	j1 := 1;
	i2 := n;
	j2 := m;

	while not row[i1] do inc(i1);
	while not col[j1] do inc(j1);
	while not row[i2] do dec(i2);
	while not col[j2] do dec(j2);

	writeln((i2 - i1 + 1) * (j2 - j1 + 1));
end.
