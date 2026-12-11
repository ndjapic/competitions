program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	SysUtils;
const
	NN = 200 * 1000;
var
	n, i: int32;
	s, r: array [1 .. NN] of string;
	ch: char;
	Line: string;
	Tokens: TStringArray;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do begin
		Readln(Line);
		Tokens := Line.Split([' '], TStringSplitOptions.ExcludeEmpty);
		s[i] := Tokens[0];
		r[i] := Tokens[1];
	end;

	for i := 1 to n do begin
		ch := r[i][1];
		if (ch = 't') or (ch = 'd') then writeln(s[i], ' sensei');
	end;

	for i := 1 to n do begin
		ch := r[i][1];
		if (ch = 's') or (ch = 'o') then writeln(s[i], ' san');
	end;
end.
