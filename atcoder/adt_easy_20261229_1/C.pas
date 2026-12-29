program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, Generics.Defaults;
var
	n, k, i: int32;
	t: string;
	s: TList<string>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, k);

	s := TList<string>.Create;
	for i := 1 to n do begin
		readln(t);
		if i <= k then begin
			s.Add(t);
			s.Exchange(i-1, Random(i));
		end;
	end;
	s.Sort;

	for i := 0 to k-1 do writeln(s[i]);
	s.Free;
end.
