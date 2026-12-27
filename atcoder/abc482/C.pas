program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Defaults, Generics.Collections, Math;
var
	h, w, n, q, i, j, row, col, l, r: int32;
	tp: int8;
	Rows, Cols: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function BisectRows(x: int32): int32;
var
	l, r, m: int32;
begin
	l := -1;
	r := n;
	while r-l > 1 do begin
		m := (r+l) div 2;
		if Rows[m] <= x then
			l := m
		else
			r := m;
	end;
	result := r;
end;

function BisectCols(x: int32): int32;
var
	l, r, m: int32;
begin
	l := -1;
	r := n;
	while r-l > 1 do begin
		m := (r+l) div 2;
		if Cols[m] <= x then
			l := m
		else
			r := m;
	end;
	result := r;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(h, w, n, q);

	Rows := TList<int32>.Create;
	Cols := TList<int32>.Create;
	for i := 1 to n do begin
		readln(row, col);
		Rows.Add(row);
		Cols.Add(col);
	end;
	Rows.Sort;
	Cols.Sort;

	for j := 1 to q do begin
		readln(tp, l, r);
		case tp of
			1: writeln(BisectRows(r) - BisectRows(l-1));
			2: writeln(BisectCols(r) - BisectCols(l-1));
		end;
	end;

	Rows.free;
	Cols.free;
end.
