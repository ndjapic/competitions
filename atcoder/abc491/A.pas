program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	SysUtils;
var
	i: int8;
	v: array [1 .. 2] of int8;
	s: array [1 .. 2] of string;
	Line: string;
	Tokens: TStringArray;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	for i := 1 to 2 do begin
		Readln(Line);
		Tokens := Line.Split([' '], TStringSplitOptions.ExcludeEmpty);
		s[i] := Tokens[0];
		v[i] := StrToInt(Tokens[1]);
	end;

	if v[1] > v[2] then
		writeln(s[1])
	else if v[2] > v[1] then
		writeln(s[2])
	else
		writeln('DRAW');
end.
