program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, SysUtils;
const
	NN = 100;
var
	n, i: int8;
	Line: string;
	w: TStringArray;
	seen: TDictionary<string, boolean>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	Readln(Line);
	w:= Line.Split([' '], TStringSplitOptions.ExcludeEmpty);

	seen := TDictionary<string, boolean>.Create;
	seen.AddOrSetValue('and', true);
	seen.AddOrSetValue('not', true);
	seen.AddOrSetValue('that', true);
	seen.AddOrSetValue('the', true);
	seen.AddOrSetValue('you', true);

	i := 0;
	while (i < n) and not seen.ContainsKey(w[i]) do inc(i);

	if i < n then
		writeln('Yes')
	else
		writeln('No');
	seen.Free;
end.
