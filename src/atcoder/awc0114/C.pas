program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unfinished
uses
	Generics.Defaults, Generics.Collections, Math;
const
	NN = 200 * 1000;
type
	TChest = record
		x, c: int32;
	end;

function CompareChests(constref L, R: TChest): Integer;
begin
	Result := CompareValue(L.x, R.x);
end;

function ReadAndSort(n: int32): TList<TChest>;
var
	i: int32;
	c: TChest;
begin
	Result := TList<TChest>.Create;
	Result.Capacity := n;
	for i := 0 to n-1 do begin
		ReadLn(c.x, c.c);
		Result.Add(c);
		Result.Exchange(i, Random(i+1));
	end;
	Result.Sort(TComparer<TChest>.Construct(CompareChests));
end;

var
	n, m, i, j, k, l, r: int32;
	s: string;
	c: TChest;
	chests: TList<TChest>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, m);
	chests := ReadAndSort(n);

	for j := 1 to m do begin
		readln(l, r);
		inc()
	end;

	writeln(s);
end.
