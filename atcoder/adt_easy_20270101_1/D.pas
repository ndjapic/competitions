program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, Generics.Defaults, Math;
const
	NN = 100;
var
	n, i: int8;
	a: array [1 .. NN] of int32;
	p: TList<int8>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int8): int32;
begin
	Result := CompareValue(a[r], a[l]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n);
	p := TList<int8>.Create;

	for i := 1 to n do begin
		read(a[i]);
		p.Add(i);
		p.Exchange(i-1, Random(i));
	end;
	readln;
	p.Sort(TComparer<int8>.Construct(cmp));

	writeln(p[1]);
	p.Free;
end.
