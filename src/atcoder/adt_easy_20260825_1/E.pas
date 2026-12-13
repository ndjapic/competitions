program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #dp #dfs
uses
	generics.collections;
type
	TRec = record
		i: int8;
		y: int64;
	end;
var
	n, i: int8;
	j: int32;
	x: int64;
	a: array of array of int32;
	l: array of int32;
	dp: TDictionary<TRec, int64>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function dfs(i: int8; y: int64): int64;
var
	j: int32;
	p: TRec;
begin
	p.i := i;
	p.y := y;

	if not dp.TryGetValue(p, result) then begin
		if i < n then begin

			result := 0;
			for j := 0 to l[i]-1 do
				if y mod a[i][j] = 0 then
					inc(result, dfs(i+1, y div a[i][j]));

		end else if y = 1 then
			result := 1;

		dp.AddOrSetValue(p, result);
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, x);
	setlength(a, n);
	setlength(l, n);

	for i := 0 to n-1 do begin
		read(l[i]);
		setlength(a[i], l[i]);
		for j := 0 to l[i]-1 do read(a[i][j]);
		readln;
	end;

	dp := TDictionary<TRec, int64>.Create;
	writeln(dfs(0, x));
	dp.Free;
end.
