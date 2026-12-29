program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, SysUtils;
var
	n, i: int32;
	s: string;
	w: TStringArray;
	d: TDictionary<string, Boolean>;
	Value: Boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);
	w := s.Split([' '], TStringSplitOptions.ExcludeEmpty);

	d := TDictionary<string, Boolean>.Create;
	d.AddOrSetValue('and', True);
	d.AddOrSetValue('not', True);
	d.AddOrSetValue('that', True);
	d.AddOrSetValue('the', True);
	d.AddOrSetValue('you', True);

	i := 0;
	while (i < n) and not d.TryGetValue(w[i], Value) do inc(i);

	if i < n then
		writeln('Yes')
	else
		writeln('No');
	d.Free;
end.
