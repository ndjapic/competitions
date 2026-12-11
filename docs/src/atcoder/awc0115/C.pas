program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Defaults, Generics.Collections;
var
	n, i, k, p: int32;
	a: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function ReadAndSort: TList<int32>;
var
	i, h: int32;
begin
	Result := TList<int32>.Create;
	for i := 0 to n-1 do begin
		Read(h);
		if h < 1 then begin
			Result.Add( (1-h + p-1) div p );
			Result.Exchange(Result.Count - 1, Random(Result.Count));
		end;
	end;
	ReadLn;
	Result.Sort;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, k, p);
	a := ReadAndSort;

	i := 0;
	while (i < a.Count) and (k >= a[i]) do begin
		dec(k, a[i]);
		inc(i);
	end;

	writeln(a.Count - i);

	a.Free;
end.
