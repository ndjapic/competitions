program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	HH = 50;
var
	h, w, i, j, u, d, l, r: int8;
	c: array [1 .. HH] of string;
	row, col: array [1 .. HH] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(h, w);

	for i := 1 to h do row[i] := false;
	for j := 1 to w do col[j] := false;

	for i := 1 to h do begin
		readln(c[i]);
		for j := 1 to w do
			if c[i][j] = '#' then begin
				row[i] := true;
				col[j] := true;
			end;
	end;

	u := 1;
	d := h;
	l := 1;
	r := w;

	while row[u] = false do inc(u);
	while row[d] = false do dec(d);
	while col[l] = false do inc(l);
	while col[r] = false do dec(r);

	for i := u to d do begin
		for j := l to r do write(c[i][j]);
		writeln;
	end;
end.
