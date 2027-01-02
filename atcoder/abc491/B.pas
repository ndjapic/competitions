program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, Generics.Defaults, Math;
const
	NN = 100;
var
	n, i: int8;
	found: boolean;
	a: array [1 .. NN] of int8;
	p: TList<int8>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function CompareBids(constref l, r: int8): int32;
begin
	Result := CompareValue(a[l], a[r]);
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
	p.Sort(TComparer<int8>.Construct(CompareBids));

	i := n;
	found := false;
	while (i > 0) and not found do begin
		dec(i);
		found := ((i = n-1) or (a[p[i+1]] > a[p[i]])) and ((i = 0) or (a[p[i-1]] < a[p[i]]));
	end;

	if found then
		writeln(p[i])
	else
		writeln(-1);
	p.Free;
end.
