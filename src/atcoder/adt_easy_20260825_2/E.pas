program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #dp #dfs
uses
	generics.collections, generics.defaults, math;
const
	NN = 50 * 1000;
var
	n, i: int32;
	s: array [1 .. NN] of string;
	p: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int32): int32;
begin
	result := CompareStr(t[l], t[r]);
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
